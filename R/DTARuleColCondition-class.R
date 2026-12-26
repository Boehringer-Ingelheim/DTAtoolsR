#' @title DTARuleColCondition Class
#' @description
#' A rule for validating data tables with conditions
#'
#' @import S7
#' @importFrom cli cli_abort
#' @export
#'
#' @param id Character. A unique identifier for the rule.
#' @param description Character or NULL. Free-text description of the rule.
#' @param condition List. Conditions to check, as a mapping of column name to
#'   one or more operators, e.g. `list(AGE = list(greater = 18, less = 65))`.
#'   All operators given for a column must hold. A YAML sequence of
#'   single-column mappings is accepted and normalised to this form.
#' @param then List. Conditions that must be true if the `condition` clause is
#'   met. Same structure as `condition`.
#' @return An object of class `DTARuleColCondition`.
#'
#' @examples
#' # Create a col_condition rule
#' DTAtools::DTARuleColCondition(
#'   id = "check_gfreasnd2",
#'   condition = list(
#'     GFREASND = list(
#'       empty = FALSE
#'     )
#'   ),
#'   then = list(
#'     GFSTAT = list(
#'       empty = FALSE
#'     ),
#'     GFORRES = list(
#'       empty = TRUE
#'     )
#'   )
#' )
#' @include DTARule-class.R
DTARuleColCondition <- S7::new_class(
  # nolint: object_name_linter.
  "DTARuleColCondition",
  parent = DTARule,
  # Constructor for the DTARule class
  constructor = function(
    id,
    description = NULL,
    condition = NULL,
    then = NULL
  ) {
    if (is.null(condition) || length(condition) < 1) {
      cli_abort("'condition' must be a non-empty list of conditions.")
    }
    if (is.null(then) || length(then) < 1) {
      cli_abort("'then' must be a non-empty list of conditions.")
    }

    # Accept the YAML sequence form (`- COLUMN:` under `condition:`) and store
    # the canonical named form, so every consumer sees one shape.
    condition <- dta_normalize_conditions(condition, arg = "condition")
    then <- dta_normalize_conditions(then, arg = "then")

    # Create the class object
    new_object(
      DTAtools::DTARule(
        id = id,
        type = "col_condition",
        description = description
      ),
      condition = dta_without_int64(condition),
      then = dta_without_int64(then)
    )
  },

  # Define the properties of the class
  properties = list(
    id = class_character, # Unique identifier for the rule
    type = class_character, # Type of the rule
    condition = class_character_or_list,
    then = class_character_or_list
  ),
  validator = function(self) {
    # The id is validated once, by the DTARule parent validator S7 runs first.
    if (!identical(self@type, "col_condition")) {
      cli_abort("{.arg type} must be {.val col_condition}.")
    }
    if (is.null(self@condition) || length(self@condition) < 1) {
      cli_abort("'condition' must be a non-empty list of conditions.")
    }
    if (is.null(self@then) || length(self@then) < 1) {
      cli_abort("'then' must be a non-empty list of conditions.")
    }
    # The property union still admits a bare character for backward
    # compatibility, but nothing can evaluate one: reject it here rather than
    # letting it reach the engine and silently pass every row.
    if (!is.list(self@condition)) {
      cli_abort(
        "'condition' must map column names to operators, not a character string."
      )
    }
    if (!is.list(self@then)) {
      cli_abort(
        "'then' must map column names to operators, not a character string."
      )
    }
    # An assigned clause is held to the form and arity construction applies.
    dta_normalize_conditions(self@condition, arg = "condition")
    dta_normalize_conditions(self@then, arg = "then")
    NULL
  }
)


#' @importFrom cli cli_alert_info cli_alert cli_text
#' @name print
#' @export
method(print, DTARuleColCondition) <- function(x, ...) {
  # nolint
  cli::cli_div(theme = list(span.emph = list(color = "orange")))
  cli_text("<{.emph DTARuleColCondition}> : {.field {x@id}}")
  if (!is.null(x@description)) cli_text("{x@description}")

  # The shared one-line wording names every column, test and value of both
  # clauses. Assigned to a variable first so braces in a value are printed
  # literally, not interpolated by cli.
  summary_text <- .rule_summary(x)
  cli_alert_info("{summary_text}")
  invisible(x)
}


#' @title Create an Example Column-Condition Rule
#' @description
#' create example for DTARuleColCondition
#' @param index Which example to return; only 1.
#' @importFrom cli cli_abort
#' @examples
#' create_example_DTARuleColCondition()
#' @name create_example_DTARuleColCondition
#' @return An example \code{DTARuleColCondition} object.
#' @export
create_example_DTARuleColCondition <- function(index = 1) {
  # nolint
  if (index == 1) {
    return(DTAtools::DTARuleColCondition(
      id = "rule3",
      condition = list(age = list(equals = 18)),
      then = list(status = list(equals = "adult"))
    ))
  } else {
    cli::cli_abort("Invalid index: {index}. Must be 1.")
  }
}


# check() method for DTARuleColCondition; documented at ?check (generic).
method(check, DTARuleColCondition) <- function(x, tab) {
  cli::cli_abort(
    "{.fn check} is not implemented for rules; use {.fn validate_table} on a table instead.",
    class = "dta_rule_check_not_implemented"
  )
}


#' @export
#' @name as.list
#' @usage NULL
method(as.list, DTARuleColCondition) <- function(x, ...) {
  list(
    id = x@id,
    type = x@type,
    description = x@description,
    # In the canonical form: a clause assigned after construction is not yet.
    condition = dta_normalize_conditions(x@condition, arg = "condition"),
    then = dta_normalize_conditions(x@then, arg = "then")
  )
}
