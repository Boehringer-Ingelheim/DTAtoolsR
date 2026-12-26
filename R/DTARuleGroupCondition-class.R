#' @title DTARuleGroupCondition Class
#' @description
#' A grouped cross-row rule that evaluates named conditions within each group
#' and applies constraint logic between those conditions.
#'
#' @import S7
#' @importFrom cli cli_abort
#' @export
#'
#' @param id Character. A unique identifier for the rule.
#' @param description Character or NULL. Free-text description of the rule.
#' @param group_by Character vector. Columns used to define the groups.
#' @param conditions Named list of named conditions. Each entry maps a
#'   condition name to a column-condition mapping in the same shape used by
#'   `DTARuleColCondition`. Required: at least one uniquely named condition.
#' @param constraints List of constraint specifications; required and
#'   non-empty. Supported constraint `type` values are `mutually_exclusive`
#'   (alias: `not_both`) and `requires` (alias: `implies`). Every constraint
#'   may carry an `id` (default `constraint_<i>`, `i` being its position, and
#'   unique across the rule) and a `message`. A `mutually_exclusive` constraint
#'   names two conditions in `left` and `right`, with optional `left_scope` and
#'   `right_scope`. A `requires` constraint names `if` and `then` conditions,
#'   with optional `if_scope` and `then_scope`. Each scope is `"any"` or
#'   `"all"` and defaults to `"any"`. All condition names must be defined in
#'   `conditions`. A constraint accepts exactly the keys named here for its
#'   type; any other key, a misspelt scope (`then_scop`) or a key of the other
#'   type (`if_scope` on a `mutually_exclusive` constraint) included, is an
#'   error of class `dta_group_constraint_unknown_key` that names it, never a
#'   key read as its default. A scope is the plain word: a named or classed value,
#'   or a mapping that merely holds the word, is refused
#'   (`dta_group_constraint_invalid_scope`). A list assigned to `@constraints`
#'   of a built rule is held to the same keys, scopes and required condition
#'   names, and is stored as assigned, so it must write each `type` as the
#'   canonical plain word -- the aliases are resolved only at construction
#'   (`dta_group_constraint_unsupported_type`) -- and give each constraint a
#'   plain text `id` (`dta_group_constraint_missing_id`).
#' @return An object of class `DTARuleGroupCondition`.
#'
#' @examples
#' DTAtools::DTARuleGroupCondition(
#'   id = "sample_visit_status_logic",
#'   group_by = c("SUBJIDN", "GFREFID", "VISIT"),
#'   conditions = list(
#'     c1_failed = list(GFREASND = list(empty = FALSE)),
#'     c2_reported = list(GFREASND = list(empty = TRUE), GFORRES = list(empty = FALSE)),
#'     c3_not_done = list(GFSTAT = list(equals = "NOT DONE"))
#'   ),
#'   constraints = list(
#'     list(type = "mutually_exclusive", left = "c1_failed", right = "c2_reported"),
#'     list(type = "requires", `if` = "c1_failed", `then` = "c3_not_done")
#'   )
#' )
#' @include DTARule-class.R
DTARuleGroupCondition <- S7::new_class(
  "DTARuleGroupCondition",
  parent = DTARule,
  constructor = function(
    id,
    description = NULL,
    group_by = NULL,
    conditions = NULL,
    constraints = NULL
  ) {
    if (is.null(group_by) || length(group_by) < 1) {
      cli_abort(c(
        "Invalid {.arg group_by} in group_condition rule {.val {id}}.",
        x = "No grouping columns were provided.",
        i = "Provide one or more existing table columns, e.g. {.val c('SUBJECT_ID', 'VISIT')}."
      ))
    }
    if (is.list(group_by)) {
      group_by <- unlist(group_by)
    }
    if (!is.character(group_by) || any(!nzchar(group_by))) {
      cli_abort(c(
        "Invalid {.arg group_by} in group_condition rule {.val {id}}.",
        x = "Each grouping entry must be a non-empty character column name.",
        i = "Example: {.val c('SUBJECT_ID', 'VISIT')}."
      ))
    }

    if (is.null(conditions) || !is.list(conditions) || length(conditions) < 1) {
      cli_abort(c(
        "Invalid {.arg conditions} in group_condition rule {.val {id}}.",
        x = "No named conditions were provided.",
        i = "Expected shape: {.val list(c1 = list(COL = list(equals = 'X')))}."
      ))
    }

    condition_names <- names(conditions)
    if (is.null(condition_names) || any(!nzchar(condition_names))) {
      cli_abort(c(
        "Invalid {.arg conditions} in group_condition rule {.val {id}}.",
        x = "Every condition needs a non-empty name.",
        i = "Example names: {.val c('c_failed', 'c_reported')}."
      ))
    }
    if (anyDuplicated(condition_names)) {
      dupes <- unique(condition_names[duplicated(condition_names)])
      cli_abort(c(
        "Invalid {.arg conditions} in group_condition rule {.val {id}}.",
        x = "Condition names must be unique.",
        i = "Duplicate name{?s}: {.val {dupes}}."
      ))
    }

    normalized_conditions <- dta_normalize_group_conditions(conditions)

    normalized_constraints <- dta_normalize_group_constraints(constraints, condition_names)

    new_object(
      DTAtools::DTARule(
        id = id,
        type = "group_condition",
        description = description
      ),
      group_by = as.character(group_by),
      conditions = dta_without_int64(normalized_conditions),
      constraints = normalized_constraints
    )
  },
  properties = list(
    id = class_character,
    type = class_character,
    group_by = class_character,
    conditions = class_list_or_null,
    constraints = class_list_or_null
  ),
  validator = function(self) {
    # The id is validated once, by the DTARule parent validator S7 runs first.
    if (!identical(self@type, "group_condition")) {
      cli_abort("{.arg type} must be {.val group_condition}.")
    }
    if (is.null(self@group_by) || length(self@group_by) < 1 || any(!nzchar(self@group_by))) {
      cli_abort("'group_by' must be a non-empty character vector of columns.")
    }
    if (is.null(self@conditions) || !is.list(self@conditions) || length(self@conditions) < 1) {
      cli_abort("'conditions' must be a non-empty named list.")
    }
    if (is.null(names(self@conditions)) || any(!nzchar(names(self@conditions)))) {
      cli_abort("Each group condition must have a non-empty name.")
    }
    if (anyDuplicated(names(self@conditions))) {
      cli_abort("Condition names in 'conditions' must be unique.")
    }
    if (is.null(self@constraints) || !is.list(self@constraints) || length(self@constraints) < 1) {
      cli_abort("'constraints' must be a non-empty list.")
    }
    # `rule@constraints <- ...` stores what it is given, so it is held to the
    # grammar construction applies. The normaliser only judges here, and the
    # evaluator reads the canonical type names alone, so an alias is refused
    # rather than stored and never evaluated. Condition names are not judged: a
    # rule naming an unknown one fails when it runs (dta_rule_not_applicable).
    dta_normalize_group_constraints(self@constraints, condition_names = NULL, assigned = TRUE)
    # So is `rule@conditions <- ...`.
    dta_normalize_group_conditions(self@conditions)
    NULL
  }
)

# The named conditions of a group rule, each in the canonical form. One that
# tests no column would hold on every row, so it is refused.
dta_normalize_group_conditions <- function(conditions) {
  out <- lapply(names(conditions), function(name) {
    clauses <- dta_normalize_conditions(conditions[[name]], arg = name)
    if (length(clauses) == 0L) {
      cli_abort("Group condition {.val {name}} tests no column.", class = "dta_group_condition_empty")
    }
    clauses
  })
  names(out) <- names(conditions)
  out
}

#' @keywords internal
dta_normalize_group_constraints <- function(constraints, condition_names, assigned = FALSE) {
  if (is.null(constraints) || !is.list(constraints) || length(constraints) < 1) {
    cli_abort(c(
      "Invalid {.arg constraints} for group_condition rule.",
      x = "No constraint definitions were provided.",
      i = "Provide at least one constraint of type {.val mutually_exclusive} or {.val requires}."
    ))
  }

  is_plain_string <- function(x) is.character(x) && length(x) == 1L && is.null(attributes(x))

  normalize_scope <- function(scope, arg_name) {
    scope <- scope %||% "any"
    # identical(), which is what the evaluation asks: a named or classed value,
    # or a mapping that merely holds the word, would be stored and read as "any".
    if (!identical(scope, "any") && !identical(scope, "all")) {
      cli_abort(
        c(
          "Invalid scope value in group_condition constraint.",
          # Only a single plain word is shown: anything else may hold any amount.
          x = if (is_plain_string(scope)) {
            "Field {.field {arg_name}} has value {.val {scope}}."
          } else {
            "Field {.field {arg_name}} does not hold one plain word."
          },
          i = "Allowed values are {.val any} or {.val all}."
        ),
        class = "dta_group_constraint_invalid_scope"
      )
    }
    scope
  }

  # The keys a constraint of each type reads, and no others. A key outside its
  # type's list is a misspelling or belongs to the other type, and the reader
  # would drop it and put the default in its place -- for a scope, "any" where
  # the author wrote "all", which changes what the rule enforces.
  allowed_keys <- list(
    mutually_exclusive = c("id", "type", "message", "left", "right", "left_scope", "right_scope"),
    requires = c("id", "type", "message", "if", "then", "if_scope", "then_scope")
  )

  # Every key is read with `[[`, which matches a name exactly: `$` would let an
  # absent `left` be answered by `left_scope`.
  out <- lapply(seq_along(constraints), function(i) {
    cst <- constraints[[i]]
    if (!is.list(cst) || length(cst) == 0) {
      cli_abort(c(
        "Invalid constraint at index {.val {i}} in group_condition rule.",
        x = "Each constraint must be a non-empty list.",
        i = "Expected fields depend on type: left/right for mutually_exclusive, if/then for requires."
      ))
    }

    # Only one atomic value is read as a type; anything else is none.
    given_type <- cst[["type"]]
    ctype <- if (is.atomic(given_type) && length(given_type) == 1L) as.character(given_type) else ""
    if (!assigned) {
      ctype <- switch(ctype,
        not_both = "mutually_exclusive",
        implies = "requires",
        ctype
      )
    } else if (!identical(given_type, ctype)) {
      # An assigned list is stored as written, and the evaluation reads the
      # plain word only.
      ctype <- ""
    }

    cid <- cst[["id"]] %||% paste0("constraint_", i)
    if (!is_plain_string(cid) || is.na(cid)) {
      cli_abort(
        "Invalid constraint at index {.val {i}}: its {.field id} must be plain text.",
        class = "dta_group_constraint_missing_id"
      )
    }
    msg <- cst[["message"]] %||% NULL
    if (!is.null(msg) && !(is.character(msg) && length(msg) == 1L && !is.na(msg))) {
      cli_abort(
        "Invalid constraint {.val {cid}} (index {.val {i}}): its {.field message} must be one string.",
        class = "dta_group_constraint_invalid_message"
      )
    }

    if (ctype %in% names(allowed_keys)) {
      allowed <- allowed_keys[[ctype]]
      given <- names(cst) %||% rep("", length(cst))
      unknown <- unique(given[!given %in% allowed])
      if (length(unknown) > 0L) {
        shown <- ifelse(nzchar(unknown), unknown, "(no name)")
        # No cli pluralisation here: with several values in the message it
        # cannot tell which one counts.
        noun <- if (length(shown) == 1L) "key" else "keys"
        cli_abort(
          c(
            "Unknown {noun} {.val {shown}} in constraint {.val {cid}} (index {.val {i}}).",
            "i" = "A {.val {ctype}} constraint accepts exactly {.val {allowed}}."
          ),
          class = "dta_group_constraint_unknown_key",
          keys = unknown
        )
      }
    }

    if (identical(ctype, "mutually_exclusive")) {
      left <- cst[["left"]]
      right <- cst[["right"]]
      if (!is.character(left) || length(left) != 1 || !nzchar(left)) {
        cli_abort(
          c(
            "Invalid constraint {.val {cid}} (index {.val {i}}).",
            x = "Type {.val mutually_exclusive} requires a non-empty {.field left} condition name."
          ),
          class = "dta_group_constraint_missing_condition"
        )
      }
      if (!is.character(right) || length(right) != 1 || !nzchar(right)) {
        cli_abort(
          c(
            "Invalid constraint {.val {cid}} (index {.val {i}}).",
            x = "Type {.val mutually_exclusive} requires a non-empty {.field right} condition name."
          ),
          class = "dta_group_constraint_missing_condition"
        )
      }
      unknown <- setdiff(c(left, right), condition_names)
      if (!is.null(condition_names) && length(unknown) > 0) {
        cli_abort(c(
          "Constraint {.val {cid}} references unknown condition name{?s}.",
          x = "Unknown: {.val {unknown}}.",
          i = "Defined condition name{?s}: {.val {condition_names}}."
        ))
      }
      return(list(
        id = cid,
        type = ctype,
        left = left,
        right = right,
        left_scope = normalize_scope(cst[["left_scope"]], "left_scope"),
        right_scope = normalize_scope(cst[["right_scope"]], "right_scope"),
        message = msg
      ))
    }

    if (identical(ctype, "requires")) {
      if_name <- cst[["if"]]
      then_name <- cst[["then"]]
      if (!is.character(if_name) || length(if_name) != 1 || !nzchar(if_name)) {
        cli_abort(
          c(
            "Invalid constraint {.val {cid}} (index {.val {i}}).",
            x = "Type {.val requires} requires a non-empty {.field if} condition name."
          ),
          class = "dta_group_constraint_missing_condition"
        )
      }
      if (!is.character(then_name) || length(then_name) != 1 || !nzchar(then_name)) {
        cli_abort(
          c(
            "Invalid constraint {.val {cid}} (index {.val {i}}).",
            x = "Type {.val requires} requires a non-empty {.field then} condition name."
          ),
          class = "dta_group_constraint_missing_condition"
        )
      }
      unknown <- setdiff(c(if_name, then_name), condition_names)
      if (!is.null(condition_names) && length(unknown) > 0) {
        cli_abort(c(
          "Constraint {.val {cid}} references unknown condition name{?s}.",
          x = "Unknown: {.val {unknown}}.",
          i = "Defined condition name{?s}: {.val {condition_names}}."
        ))
      }
      return(list(
        id = cid,
        type = ctype,
        `if` = if_name,
        `then` = then_name,
        if_scope = normalize_scope(cst[["if_scope"]], "if_scope"),
        then_scope = normalize_scope(cst[["then_scope"]], "then_scope"),
        message = msg
      ))
    }

    cli_abort(
      c(
        "Constraint {.val {cid}} uses unsupported type {.val {ctype}}.",
        x = "Supported types are {.val mutually_exclusive} and {.val requires}.",
        i = "The aliases {.val not_both} and {.val implies} are resolved when a rule is constructed; {.code @constraints} holds the canonical names as plain text."
      ),
      class = "dta_group_constraint_unsupported_type"
    )
  })

  # Construction gives a constraint its id; an assigned list is not completed.
  if (assigned && !all(vapply(constraints, function(x) is_plain_string(x[["id"]]), logical(1)))) {
    cli_abort(
      "Each constraint assigned to {.code @constraints} needs an {.field id} written as plain text.",
      class = "dta_group_constraint_missing_id"
    )
  }

  ids <- vapply(out, function(x) x$id, character(1))
  if (anyDuplicated(ids)) {
    dupes <- unique(ids[duplicated(ids)])
    cli_abort(c(
      "Constraint ids in group_condition must be unique.",
      x = "Duplicate id{?s}: {.val {dupes}}."
    ))
  }

  out
}

#' @name print
#' @export
method(print, DTARuleGroupCondition) <- function(x, ...) {
  cli::cli_div(theme = list(span.emph = list(color = "orange")))
  cli::cli_text("<{.emph DTARuleGroupCondition}> : {.field {x@id}}")
  if (!is.null(x@description)) cli::cli_text("{x@description}")
  cli::cli_alert_info("group_by: {paste(x@group_by, collapse = ', ')}")
  cli::cli_alert_info("conditions: {length(x@conditions)}")
  cli::cli_alert_info("constraints: {length(x@constraints)}")
  invisible(x)
}

# check() method for DTARuleGroupCondition; documented at ?check (generic).
method(check, DTARuleGroupCondition) <- function(x, tab) {
  cli::cli_abort(
    "{.fn check} is not implemented for rules; use {.fn validate_table} on a table instead.",
    class = "dta_rule_check_not_implemented"
  )
}

#' @export
#' @name as.list
#' @usage NULL
method(as.list, DTARuleGroupCondition) <- function(x, ...) {
  list(
    id = x@id,
    type = x@type,
    description = x@description,
    group_by = x@group_by,
    conditions = dta_normalize_group_conditions(x@conditions),
    constraints = x@constraints
  )
}
