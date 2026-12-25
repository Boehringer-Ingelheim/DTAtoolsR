#' @title Validate Table Against Its Column Specs
#' @description Validates a data.frame against the constraints declared by its
#'   column specs, evaluating each column's values directly rather than
#'   serialising the table and running a JSON Schema validator over it.
#' @importFrom jsonlite toJSON
#' @importFrom dplyr select mutate group_by summarise across n distinct filter any_of everything where
#' @importFrom cli cli_alert_danger cli_alert_success cli_h3 cli_abort cli_alert_info
#' @param table A data.frame to validate. A lazy table (an [arrow::Dataset], a
#'   query or a record batch reader) holds no rows to look at, and is refused
#'   with a condition of class `dta_lazy_table_refused`; use [check()] on its
#'   dataset, or [validate_file_stream()] on its file.
#' @param specs A specs object.
#' @param verbose Logical. If TRUE (default), prints validation progress.
#' @details
#' All three axes -- the column specs, the rules and the import typing -- are
#' always evaluated, and all are reported in a single pass. When the table has
#' column spec errors, the returned error list additionally carries
#' `rules_valid`, `rule_errors`, `import_valid`, `n_import_errors` and
#' `import_errors`, and any rule violations are raised as a warning so they
#' cannot go unnoticed while the column spec errors are being fixed. A table
#' that passes the column specs but has rule violations, or values that cannot
#' be represented in their declared type, aborts instead.
#'
#' The column spec axis is reported per check kind -- presence, extra columns,
#' format, length, values and pattern -- rather than as one verdict, so a
#' failure names the check that failed and a pass says which checks actually
#' ran. The table's columns must be EXACTLY the declared ones: a column the
#' specs do not describe fails the axis just as an absent declared column does. A check no
#' column declares reports as `not_applicable`; one the run could not settle
#' reports as `not_checked`. Neither is a pass. A column whose specification
#' cannot be turned into a check at all is not a pass either: it is reported as
#' a finding of keyword `dta_check_not_run`, one per column, and the table is not
#' valid.
#' @return The input table, unchanged, if valid. If the table has column spec
#'   errors, returns a list with `summarised_error`, `full_error`,
#'   `columnspec_checks` (the per-check breakdown described above),
#'   `rules_valid`, `rule_errors`, `import_valid`, `n_import_errors` and
#'   `import_errors`. If the column specs are satisfied but rules are
#'   violated, or values cannot be represented in their declared type,
#'   aborts.
#' @examples
#' specs <- DTAColumnSpecCollection(
#'   columns = list(
#'     ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 4, nullable = FALSE),
#'     AGE = DTAColumnSpec(id = "AGE", type = "SAS Int", nullable = TRUE)
#'   )
#' )
#' df <- data.frame(ID = c("A001", "A002"), AGE = c(30L, 45L), stringsAsFactors = FALSE)
#' validate_table(specs, df, verbose = FALSE)
#' @export
# TODO: consider moving `validate_table()` into DTADataSet-class.R.
validate_table <- function(specs, table, verbose = TRUE) {
  details <- validate_table_detailed(specs = specs, table = table, verbose = verbose)

  # Always evaluate both axes: a column spec error must never hide a rule violation.
  rule_messages <- if (isTRUE(details$rules_valid)) {
    character(0)
  } else {
    vapply(details$rule_errors, function(x) x$message, character(1))
  }

  if (!isTRUE(details$columnspec_valid)) {
    columnspec_errors <- details$columnspec_errors
    # The per-check breakdown travels with the errors it summarises, so a caller
    # holding the returned list can say which checks failed without re-deriving
    # it from the keyword column.
    columnspec_errors$columnspec_checks <- details$columnspec_checks
    columnspec_errors$rules_valid <- isTRUE(details$rules_valid)
    columnspec_errors$rule_errors <- details$rule_errors
    columnspec_errors$import_valid <- details$import_valid
    columnspec_errors$n_import_errors <- details$n_import_errors
    columnspec_errors["import_errors"] <- list(details$import_errors)

    if (length(rule_messages) > 0) {
      # Rule messages can carry YAML- or data-derived text (rule ids, column
      # names, ...); escape before it reaches cli as bullet content.
      bullets <- c("Rule violations were also found:", .cli_escape(rule_messages))
      names(bullets) <- c("", rep("x", length(rule_messages)))
      cli::cli_warn(bullets)
    }

    return(columnspec_errors)
  }

  if (length(rule_messages) > 0) {
    cli::cli_abort(c("Rule violations:", .cli_escape(rule_messages)))
  }

  # The import axis fails validation independently of column spec and rules: a value
  # that is present but not representable in its declared type fails the run on
  # its own, even when every rule that read it also reported it.
  if (!isTRUE(details$import_valid)) {
    cli::cli_abort(c(
      "Import errors:",
      x = "{details$n_import_errors} value{?s} could not be represented in the declared type."
    ))
  }

  if (isTRUE(verbose)) {
    cli::cli_alert_success("Table validation: all checks passed.")
  }

  table
}


#' @param specs A [DTAColumnSpecCollection] object.
#' @param table A data.frame to validate. Callers holding an Arrow Table
#'   convert it with `as.data.frame()` first.
#' @param verbose Logical. Whether to print progress messages. Default `TRUE`.
#' @param max_errors Integer (`Inf` is also accepted), or `NULL` (the default)
#'   to retain every reported error row. Cap on the per-cell error detail held
#'   in the returned `columnspec_errors$full_error` and `import_errors` frames.
#'   Both axes emit
#'   one row per bad cell, so a wholly mistyped column of a large table produced
#'   a frame as long as the table -- the streaming path has been bounded against
#'   exactly that since it existed, and this is the same bound for a table
#'   already in memory. Only RETENTION is capped: `n_columnspec_errors`,
#'   `n_import_errors`, `summarised_error` and the per-check breakdown are all
#'   computed from the complete frames, so the counts stay exact and no verdict
#'   can be an artefact of truncation. A frame that lost rows is flagged with a
#'   `"truncated"` attribute.
#' @param structure `NULL` (a plain table: the tabular path), or the structural
#'   findings of a matrix dataset: a list with `findings` (header findings, a
#'   column spec error frame), `rows` (`c(min, max)` row-count bounds) and
#'   `declared` (the per-keyword counts for the check summary). Any non-`NULL`
#'   value selects the matrix path; no other field is read. They are placed
#'   ahead of the cell findings: header, row count, cells. The retained frame
#'   may hold one row more than `max_errors` when the row-count finding is
#'   inserted into the head.
#' @noRd
#' @keywords internal
validate_table_detailed <- function(specs, table, verbose = TRUE, max_errors = NULL,
                                    structure = NULL) {
  # Guarded here rather than in each entry point, because this is where both
  # of them arrive: `validate_table()` and the streaming scan's in-memory
  # fallback.
  #
  # Without it, a `specs` that is not a collection -- an empty string from a
  # path where an object was meant, a NULL coerced to text, a list still being
  # assembled -- yields no schema, no rules and therefore no errors, and
  # `validate_table()` returns the table unchanged. That is exactly how this
  # function reports a delivery with nothing wrong with it, so the caller is
  # told the data is clean by a run that never looked at it.
  if (!inherits(specs, "DTAtools::DTAColumnSpecCollection")) {
    cli::cli_abort(c(
      "{.arg specs} must be a {.cls DTAColumnSpecCollection}.",
      x = "Got {.cls {class(specs)[[1]]}}.",
      i = "Nothing can be validated against a specification that is not one."
    ))
  }

  # A lazy table has no rows here: every check would pass over nothing.
  if (dta_table_is_lazy(table)) {
    cli::cli_abort(
      c(
        "{.arg table} is held lazily, so {.fn validate_table} would report it valid without reading a row.",
        i = "Use {.fn check} on its dataset, or {.fn validate_file_stream} on its file."
      ),
      class = "dta_lazy_table_refused"
    )
  }

  # Decidable from the names, so it is settled before the table is read rather
  # than at the structural gate near the end of this function -- which reaches
  # the same refusal, but only after every per-column check has run against a
  # column set one of whose members was never visible to it.
  dta_abort_on_duplicate_columns(names(table))

  # Read before the table is touched: these were recorded when the table was
  # typed at import, and they ride on the table so they cannot be separated
  # from the data they describe.
  carried_import_issues <- dta_carried_import_issues(table)

  # Arrow reads all-empty columns as its `null` type, which converts to a
  # `vctrs_unspecified` vector in R. That class has no usable type for the
  # column checks (it is neither character nor numeric). These columns hold
  # only missing values, so coerce them to an all-NA character vector. The
  # checks then validate them correctly: nullable columns pass, non-nullable
  # columns are flagged as missing.
  unspecified_cols <- vapply(
    table,
    function(col) inherits(col, "vctrs_unspecified"),
    logical(1)
  )
  if (any(unspecified_cols)) {
    table[unspecified_cols] <- lapply(
      table[unspecified_cols],
      function(col) rep(NA_character_, length(col))
    )
  }

  if (isTRUE(verbose)) {
    cli::cli_h3("validating with column specs")
  }

  # Evaluated column-wise against the specs rather than row-wise against a JSON
  # Schema validator. The constraints are still derived by `as_json_schema()`;
  # only their evaluation changed. See R/columnSpecChecks.R.
  #
  # The chunking and progress bar this replaces existed to keep the JSON
  # payload handed to the validator bounded. Nothing is serialised now, so
  # neither is needed, and the whole-column form is what a streaming
  # implementation can later push into a scan.
  #
  # Compiled here rather than inside `dta_columnspec_errors()` because the
  # per-check report needs the same schemas to say which constraints the specs
  # declare at all; deriving them twice would pay for several S7 dispatches per
  # column to obtain the identical answer.
  columnspec_schemas <- dta_compile_columnspec_schemas(specs)
  schema_result <- dta_columnspec_errors(specs, table, schemas = columnspec_schemas)
  summarised_error <- schema_result$summarised_error
  full_error <- schema_result$full_error

  # Structure of a matrix dataset: header findings, then the row-count finding,
  # then the cells, so retention keeps the structural rows first.
  if (!is.null(structure)) {
    full_error <- rbind(
      structure$findings,
      dta_matrix_rowcount_finding(nrow(table), structure$rows),
      full_error
    )
    rownames(full_error) <- NULL
    summarised_error <- dta_summarise_columnspec_errors(full_error)
    # No findings at all is `NULL`, as on the tabular and streaming paths.
    if (nrow(full_error) == 0) {
      full_error <- NULL
    }
  }

  # A column whose checks could not be run. `dta_columnspec_errors()` skipped
  # its value checks, which is not the same as the column passing them: with no
  # finding the table would be reported valid on data nobody examined. The
  # findings go AHEAD of everything else, so that the retention cap below cannot
  # push them out of the frame that is kept, and in the same place on the
  # streaming path, so both engines report the same frame.
  not_run_error <- dta_columnspec_not_run_errors(columnspec_schemas)
  if (!is.null(not_run_error)) {
    full_error <- if (is.null(full_error)) {
      not_run_error
    } else {
      rbind(not_run_error, full_error)
    }
    rownames(full_error) <- NULL
    summarised_error <- dta_summarise_columnspec_errors(full_error)
  }

  # A column the specs do not declare. `dta_columnspec_errors()` iterates the
  # SPECS, so it cannot report one: an undeclared column is not a constraint
  # that failed, it is a column the loop never visits. Decided here from the
  # names, exactly as the streaming path decides it from the header, so that
  # both paths reach the same verdict on the same table.
  unexpected_error <- dta_unexpected_column_errors(
    dta_structure_findings(specs, names(table))
  )
  if (!is.null(unexpected_error)) {
    full_error <- if (is.null(full_error)) {
      unexpected_error
    } else {
      rbind(full_error, unexpected_error)
    }
    rownames(full_error) <- NULL
    # Re-derived from the whole frame rather than appended to: the summary folds
    # the object-level keywords together, so it is not the concatenation of the
    # two summaries taken separately.
    summarised_error <- dta_summarise_columnspec_errors(full_error)
  }

  has_columnspec_errors <- !is.null(full_error) && nrow(full_error) > 0

  # An empty table settles exactly two checks, both of them about its shape:
  # whether the columns its specs declare are there, and whether it carries any
  # the specs do not. Both are decidable from the column names alone, and they
  # are what make an empty table meaningful -- a correctly shaped table with no
  # rows says "the analysis ran and found nothing", where a table missing half
  # its columns says something went wrong upstream.
  #
  # The value checks -- type, length, pattern, permitted values -- are
  # properties of values, and there are none, so they report as unsettled
  # rather than as a pass they never earned.
  scanned_rows <- nrow(table) > 0
  columnspec_checks <- dta_columnspec_check_summary(
    columnspec_schemas,
    tally = dta_columnspec_error_tally(full_error),
    settled = if (scanned_rows) {
      NULL
    } else if (is.null(structure)) {
      c("required", "additionalProperties")
    } else {
      c("required", "additionalProperties", dta_matrix_structure_keywords())
    },
    matrix = !is.null(structure),
    structure_declared = structure$declared
  )

  if (isTRUE(verbose)) {
    dta_report_columnspec_checks(
      columnspec_checks,
      unchecked_reason = "the table has no rows"
    )
  }

  rule_results <- list()
  rule_errors <- list()
  rules_valid <- TRUE
  rules_list <- tryCatch(specs@rules, error = function(e) NULL)
  if (is.null(rules_list)) {
    rules_list <- list()
  }

  if (length(rules_list) > 0) {
    if (isTRUE(verbose)) {
      cli::cli_h3("validating with rules")
    }

    rule_results <- apply_rules(rules_list, table, verbose = verbose)
    rule_errors <- Filter(function(x) !isTRUE(x$valid), rule_results)
    rules_valid <- length(rule_errors) == 0
  }

  # Import axis, from two sources.
  #
  # Import time: the table was typed against its column specs when it was read,
  # and every value that could not be represented in its declared type was made
  # NA and recorded. This is the primary source -- it covers every specified
  # column, whether or not a rule happens to read it.
  #
  # Rule time: every column a rule reads as a number is scanned for values that
  # are present in the source but not representable as a number. This still
  # catches the columns the import layer does not type (no spec, or a Char
  # column a rule nevertheless compares numerically), and those rows are *also*
  # counted as rule violations, so no error moves from one axis to the other.
  import_errors <- dta_merge_import_errors(
    carried_import_issues,
    dta_collect_import_errors(rule_results, specs)
  )
  # Exact, even when the per-column cap truncated the retained rows, so `ok` is
  # never affected by truncation.
  n_import_errors <- dta_import_error_count(import_errors)
  import_valid <- n_import_errors == 0L
  if (n_import_errors == 0L) {
    import_errors <- NULL
  }

  # Report the import axis with the same visibility as the column spec and rule
  # axes above. Without this, a table whose only defect is an unconvertible
  # value prints the schema success line and the rules success line, then
  # fails downstream with no stated cause -- actively misleading for a
  # clinical data package.
  if (isTRUE(verbose)) {
    cli::cli_h3("validating imports")

    if (import_valid) {
      cli::cli_alert_success("All values were imported cleanly into their declared types.")
    } else {
      preview <- utils::head(import_errors, 5)
      for (i in seq_len(nrow(preview))) {
        raw_display <- substr(as.character(preview$raw[i]), 1L, 80L)
        cli::cli_alert_danger(
          "Row {preview$row[i]}, column '{preview$column[i]}': value \"{raw_display}\" could not be represented as {preview$declared_type[i]}."
        )
      }
      n_more <- nrow(import_errors) - nrow(preview)
      if (n_more > 0) {
        cli::cli_alert_danger("... and {n_more} more import error{?s}.")
      }

      affected_columns <- unique(import_errors$column)
      cli::cli_alert_danger(
        "{n_import_errors} value{?s} could not be represented in the declared type ({length(affected_columns)} column{?s}: {affected_columns})."
      )
    }
  }

  # 0L, not 0: `nrow()` on the other branch is an integer, so a bare `0` made
  # this field a double exactly when the count was zero and an integer
  # otherwise. Every other count in the package is an integer, and the
  # streaming path reports one here too, so the type must not depend on
  # whether anything failed.
  n_columnspec_errors <- if (is.null(full_error)) 0L else nrow(full_error)

  # Retention is capped LAST, after every count, summary and per-check verdict
  # above has been taken from the complete frames. A cap that reached those
  # would let a memory bound decide a pass/fail verdict, which is the one thing
  # truncation must never be able to do.
  full_error <- dta_truncate_error_frame(full_error, max_errors)
  import_errors <- dta_truncate_error_frame(import_errors, max_errors)

  details <- list(
    ok = NA,
    columnspec_valid = !has_columnspec_errors,
    rules_valid = isTRUE(rules_valid),
    import_valid = isTRUE(import_valid),
    n_columnspec_errors = n_columnspec_errors,
    n_rule_errors = length(rule_errors),
    n_import_errors = n_import_errors,
    columnspec_errors = list(
      summarised_error = summarised_error,
      full_error = full_error
    ),
    # Which of the column spec checks passed, failed, never applied, or could
    # not be settled. The aggregate count above says how much went wrong; this
    # says what kind, and -- for a check with no violations -- whether that is a
    # pass or the absence of a check.
    columnspec_checks = columnspec_checks,
    rule_results = rule_results,
    rule_errors = rule_errors,
    import_errors = import_errors,
    result_version = 2L
  )

  details$ok <- dta_details_ok(details)
  details
}


#' @title Overall Validity from the Three Validation Axes
#' @description
#' A table is valid only when all three independent axes pass: the column specs
#' (schema), the rules, and the import axis. A value that could not be
#' represented in its declared type fails the run on its own, regardless of what
#' column spec and rules report about the coerced column.
#'
#' `NA` on any axis ("unknown", e.g. an artifact written before the import axis
#' existed) is not a pass.
#' @param details A list carrying `columnspec_valid`, `rules_valid` and
#'   `import_valid`.
#' @return `TRUE` only when all three axes are `TRUE`.
#' @keywords internal
dta_details_ok <- function(details) {
  isTRUE(details$columnspec_valid) &&
    isTRUE(details$rules_valid) &&
    isTRUE(details$import_valid)
}


#' @title Cap the Rows Retained From a Per-Cell Error Frame
#' @description
#' Keeps at most `max_errors` rows of an error frame, flagging the result when
#' anything was dropped. The counterpart, for a table validated in one pass, of
#' the streaming path's error sink -- which has been bounded since it existed,
#' because both axes emit one row per bad cell and a dirty file therefore
#' produces a frame as long as the file.
#'
#' Unlike the sink, nothing spills to disk here: the whole table was in memory
#' to begin with, so the rows this drops can be recovered simply by validating
#' again with a larger cap.
#'
#' Only retention is capped. Every count and summary a caller reads is taken
#' from the complete frame before this runs, so truncation can never turn a
#' failing table into a passing one.
#'
#' A `max_errors` that is not a cap at all is an error, not a silent "keep
#' everything". `NA`, a negative number and a vector of two were each read as
#' "no cap" here, so a caller that computed the cap wrongly -- `NA` out of an
#' arithmetic slip, two values out of a stray `c()` -- got the unbounded frame
#' the argument exists to prevent, and got it without a word. Only `NULL` and
#' `Inf` mean "no cap", and both say so deliberately.
#' @param errors A data frame of errors, or `NULL`.
#' @param max_errors A single non-negative number, `Inf`, or `NULL`. The last
#'   two mean "no cap"; anything else is an error.
#' @return The frame, truncated to `max_errors` rows and carrying
#'   `attr(, "truncated") <- TRUE` when rows were dropped; otherwise the frame
#'   unchanged.
#' @keywords internal
dta_truncate_error_frame <- function(errors, max_errors) {
  if (is.null(max_errors)) {
    return(errors)
  }

  # Checked before the frame is looked at, so an unusable cap is reported for
  # every input rather than only for the ones with enough rows to reach it.
  # Ordered so that `||` short-circuits on length before any test that would
  # return a vector.
  if (!is.numeric(max_errors) || length(max_errors) != 1 ||
    is.na(max_errors) || max_errors < 0) {
    cli::cli_abort(c(
      "{.arg max_errors} must be a single non-negative number, {.code NULL}, or {.code Inf}.",
      x = "Got {.obj_type_friendly {max_errors}} of length {length(max_errors)}."
    ))
  }

  if (!is.data.frame(errors) || nrow(errors) == 0) {
    return(errors)
  }
  if (!is.finite(max_errors) || nrow(errors) <= max_errors) {
    return(errors)
  }

  keep <- errors[seq_len(as.integer(max_errors)), , drop = FALSE]
  # `[` keeps only names/row.names/class, and the exact error count rides on the
  # frame as an attribute of its own (see dta_import_error_count()). Dropping it
  # here would make the truncated frame report the number of rows it kept, which
  # is precisely the under-count the cap must not introduce.
  carried <- setdiff(names(attributes(errors)), c("names", "row.names", "class"))
  for (name in carried) {
    attr(keep, name) <- attr(errors, name)
  }
  rownames(keep) <- NULL
  attr(keep, "truncated") <- TRUE
  keep
}


#' @title Empty Import Error Table
#' @description
#' The canonical zero-row shape of `details$import_errors`. One row per value
#' that could not be represented in its declared type.
#' @return A zero-row data.frame with columns `row`, `column`, `raw`,
#'   `declared_type` and `reason`.
#' @keywords internal
dta_empty_import_errors <- function() {
  data.frame(
    row = integer(0),
    column = character(0),
    raw = character(0),
    declared_type = character(0),
    reason = character(0),
    stringsAsFactors = FALSE
  )
}


#' @title Declared Type of One Column
#' @description
#' Looks up the type a column spec declares, e.g. `"SAS Num"`. Returns `NA` when
#' the collection has no spec for the column, or the spec declares no type.
#' @param specs A `DTAColumnSpecCollection`, or `NULL`.
#' @param column Character. Name of the column.
#' @return A length-1 character, possibly `NA_character_`.
#' @keywords internal
dta_spec_declared_type <- function(specs, column) {
  structure <- dta_spec_column_structure(specs, column)

  if (is.null(structure)) {
    return(NA_character_)
  }

  declared <- tryCatch(as.list(structure)$type, error = function(e) NULL)
  if (is.null(declared) || length(declared) != 1 || is.na(declared)) {
    return(NA_character_)
  }

  as.character(declared)
}


#' @title Import Errors Collected From the Rule Layer
#' @description
#' Gathers the import errors every rule reported into the single frame carried
#' by `details$import_errors`, and stamps each one with the type its column
#' spec declares.
#' @param rule_results A list of rule results from `apply_rules()`.
#' @param specs A `DTAColumnSpecCollection`, or `NULL`.
#' @return A data.frame in the shape of `dta_empty_import_errors()`.
#' @keywords internal
dta_collect_import_errors <- function(rule_results, specs = NULL) {
  frames <- lapply(rule_results, function(result) {
    errors <- result$import_errors
    if (!is.data.frame(errors) || nrow(errors) == 0) NULL else errors
  })
  frames <- Filter(Negate(is.null), frames)

  if (length(frames) == 0) {
    return(dta_empty_import_errors())
  }

  out <- do.call(rbind, frames)

  # Two rules reading the same column report the same unrepresentable value.
  # That is one import error, not one per rule.
  out <- out[!duplicated(out[, c("row", "column"), drop = FALSE]), , drop = FALSE]
  # method = "radix": the column tiebreak is a character sort, and locale
  # collation ordered this same frame differently on a de_DE dev machine than
  # under CI's C collation. Radix is byte order, identical everywhere.
  out <- out[order(out$row, out$column, method = "radix"), , drop = FALSE]

  # Shared with the streaming path's collection step -- see
  # dta_apply_spec_declared_types() in R/streamingValidation.R -- so the two
  # cannot drift on how a column's declared type replaces the observed one.
  out <- dta_apply_spec_declared_types(out, specs)

  rownames(out) <- NULL
  out
}


# A validation result is read back only in the shape this version writes. One
# recorded before the import axis existed has no `result_version`, and carries
# nothing about whether values were representable in their declared type; it is
# refused rather than read as a clean import axis it never checked. `what` names
# the result for the message.
dta_assert_current_details <- function(details, what) {
  if (is.list(details) && !"result_version" %in% names(details)) {
    cli::cli_abort(
      c(
        "{what} was recorded by an older version of DTAtools and cannot be read.",
        "i" = "Run {.fn check} again with {.code force = TRUE} to record a current one."
      ),
      class = "dta_validation_details_outdated"
    )
  }
  details
}

# NOTE on `columnspec_checks`. It was added under the existing
# `result_version = 2L`, so an artifact written by an earlier build carries that
# version and is read without the field. No placeholder is invented for it,
# deliberately: the per-check breakdown needs the schemas to say which
# constraints a spec declared at all, and those are not in the artifact. A
# reconstruction from `full_error` alone could distinguish "failed" from "no
# violations recorded", but not "passed" from "never checked" -- which is the one
# distinction the field exists to make. Consumers therefore treat an absent
# `columnspec_checks` as unknown, and `check(force = TRUE)` produces it.


#' @title Tag Validation Details for Coercion
#' @description
#' Marks a `validate_table_detailed()` result so that `as.data.frame()` knows how
#' to flatten it. The list itself is untouched: names, order and contents are
#' unchanged, so every existing `details$...` caller keeps working.
#' @param details A list as returned by `validate_table_detailed()`.
#' @return The same list, with class `dta_validation_details` prepended.
#' @keywords internal
dta_as_validation_details <- function(details) {
  if (!is.list(details) || inherits(details, "dta_validation_details")) {
    return(details)
  }

  class(details) <- c("dta_validation_details", class(details))
  details
}


#' @title Coerce Validation Details to a Data Frame
#' @description
#' Flattens the detailed validation output for one table into one row per
#' reported error.
#'
#' The raw list cannot be coerced by the default method: `columnspec_errors` bundles
#' a *grouped* summary table with the *ungrouped* full error table, and those two
#' have different row counts, so `as.data.frame()` failed with "arguments imply
#' differing number of rows". This method flattens the errors themselves instead.
#' @param x A `dta_validation_details` object, as returned by
#'   `validation_errors()`.
#' @param row.names `NULL` or a character vector of row names.
#' @param optional Logical, passed to the default method's contract; unused.
#' @param ... Ignored.
#' @return A data.frame with one row per column spec error, followed by one row per
#'   rule failure, followed by one row per import error, and columns `source`,
#'   `rule_id`, `row`, `column`, `keyword` and `message`.
#' @examples
#' ds <- check(
#'   create_example_DTADataSetTabular(2),
#'   tables = "tab1",
#'   persist = FALSE,
#'   quiet = TRUE
#' )
#' errors <- as.data.frame(validation_errors(ds, table = "tab1"))
#' head(errors)
#' @export
as.data.frame.dta_validation_details <- function(
  x,
  row.names = NULL,
  optional = FALSE,
  ...
) {
  empty <- data.frame(
    source = character(0),
    rule_id = character(0),
    row = integer(0),
    column = character(0),
    keyword = character(0),
    message = character(0),
    stringsAsFactors = FALSE
  )

  full_error <- x$columnspec_errors$full_error
  schema_rows <- if (is.null(full_error) || nrow(full_error) == 0) {
    NULL
  } else {
    full_error <- as.data.frame(full_error, stringsAsFactors = FALSE)
    data.frame(
      source = "columnspec",
      rule_id = NA_character_,
      row = as.integer(full_error$row),
      column = as.character(full_error$column),
      keyword = as.character(full_error$keyword),
      message = as.character(full_error$message),
      stringsAsFactors = FALSE
    )
  }

  rule_errors <- x$rule_errors
  rule_rows <- if (is.null(rule_errors) || length(rule_errors) == 0) {
    NULL
  } else {
    data.frame(
      source = "rule",
      rule_id = vapply(
        rule_errors,
        function(e) if (is.null(e$id)) NA_character_ else as.character(e$id),
        character(1)
      ),
      row = NA_integer_,
      column = NA_character_,
      keyword = NA_character_,
      message = vapply(
        rule_errors,
        function(e) if (is.null(e$message)) NA_character_ else as.character(e$message),
        character(1)
      ),
      stringsAsFactors = FALSE
    )
  }

  import_errors <- x$import_errors
  import_rows <- if (!is.data.frame(import_errors) || nrow(import_errors) == 0) {
    NULL
  } else {
    data.frame(
      source = "import",
      rule_id = NA_character_,
      row = as.integer(import_errors$row),
      column = as.character(import_errors$column),
      keyword = as.character(import_errors$reason),
      message = dta_import_error_messages(import_errors),
      stringsAsFactors = FALSE
    )
  }

  out <- rbind(empty, schema_rows, rule_rows, import_rows)

  if (!is.null(row.names)) {
    rownames(out) <- row.names
  } else {
    rownames(out) <- NULL
  }

  out
}

# ---- matrix structure ---------------------------------------------------------

# Keywords of the header and dimension findings of a matrix dataset.
dta_matrix_structure_keywords <- function() {
  c(
    "rowLabelHeader", "propertyNames", "uniqueNames", "minProperties", "maxProperties",
    "minItems", "maxItems"
  )
}

# Refuses a malformed `structure` up front. It is internal, so a bad shape is a
# programming error in the caller, not something to coerce: a findings frame
# with other columns would otherwise fail inside rbind() far from its cause.
dta_check_structure <- function(structure) {
  if (is.null(structure)) {
    return(invisible(NULL))
  }
  findings <- structure$findings
  rows <- structure$rows
  problem <- if (!is.data.frame(findings) ||
    !identical(names(findings), names(dta_empty_columnspec_errors()))) {
    "{.field findings} must be a data frame with exactly the columns of a column spec error frame."
  } else if (!is.numeric(rows) || length(rows) != 2L || anyNA(rows) || rows[[1]] > rows[[2]]) {
    "{.field rows} must be a numeric {.code c(min, max)} with {.code min <= max}."
  }
  if (!is.null(problem)) {
    cli::cli_abort(
      c("Invalid {.arg structure}.", x = problem),
      class = "dta_structure_invalid"
    )
  }
  invisible(NULL)
}

#' @title Row-Count Finding of a Matrix Dataset
#' @param n Number of data rows seen.
#' @param rows `c(min, max)`, `max` possibly `Inf`.
#' @param partial `TRUE` when the scan stopped early: `n` is then a lower bound,
#'   so only a certain failure (`n` already above `max`) is reported.
#' @return A one-row column spec error frame, or `NULL` when within bounds.
#' @noRd
dta_matrix_rowcount_finding <- function(n, rows, partial = FALSE) {
  fmt <- function(x) format(x, scientific = FALSE, trim = TRUE)
  if (!isTRUE(partial) && n < rows[[1]]) {
    keyword <- "minItems"
    bound <- rows[[1]]
    msg <- sprintf("The file has %s data row(s); at least %s required.", fmt(n), fmt(bound))
  } else if (n > rows[[2]]) {
    keyword <- "maxItems"
    bound <- rows[[2]]
    msg <- sprintf("The file has %s data row(s); at most %s allowed.", fmt(n), fmt(bound))
  } else {
    return(NULL)
  }
  data.frame(
    row = NA_integer_,
    column = NA_character_,
    keyword = keyword,
    message = msg,
    columnspec = fmt(bound),
    data = fmt(n),
    stringsAsFactors = FALSE
  )
}
