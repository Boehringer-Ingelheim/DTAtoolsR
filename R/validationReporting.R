#' @title Retrieve Check Results
#' @description
#' Returns a programmatic summary of the latest validation/check state.
#' Unlike `check()`, this function is read-only and does not perform validation.
#'
#' Methods are available for `DTA`, `DTADataSet`, and `DTADataSetTabular`.
#' @param x A `DTA`, `DTADataSet`, or `DTADataSetTabular` object.
#' @param ... Method arguments. The `DTADataSet` and `DTADataSetTabular`
#'   methods take `tables` (names or indices of the tables to report on;
#'   `NULL` for all). The `DTA` method takes `datasets` (`NULL`, dataset
#'   names, or indices).
#' @return
#' A data.frame with one row per validation target (table), with columns:
#' `dataset`, `target`, `target_type`, `status`, `validated_at`, `run_id`,
#' `validation_run`, `n_columnspec_errors`, `n_rule_errors`,
#' `n_import_errors`, `n_targets`, `n_validated`, `n_valid`, `n_invalid`,
#' `n_skipped`, `n_not_validated`.
#'
#' The `n_targets` ... `n_not_validated` columns are counts over all
#' targets of the dataset and repeat on every row of that dataset; they are
#' not aggregated across datasets. `status` is that of [validation_status()]:
#' a target whose data or specification changed after the check is
#' `"outdated"`, has no error counts, and is counted in `n_not_validated`.
#' For a `DTA`, the per-dataset results are
#' row-bound. A dataset that is not a `DTADataSet` contributes a single row
#' with status `"not_validated"` and `NA` in the other columns.
#' @examples
#' dta <- create_example_DTA()
#' dta <- check(dta, quiet = TRUE)
#' results(dta)
#'
#' ds <- dta[["demographics"]]
#' results(ds)
#' @name results
#' @include DTA-class.R DTADataSet-class.R DTADataSetTabular-class.R
#' @export
results <- S7::new_generic("results", "x")

#' @keywords internal
dta_results_from_status <- function(status_df, dataset_name = NA_character_) {
  if (is.null(status_df) || nrow(status_df) == 0) {
    # `dataset` must be zero-length here like every other column. Recycling the
    # length-1 `dataset_name` against zero-length columns is not a recycle at
    # all: data.frame() aborts with "arguments imply differing number of rows",
    # so this branch used to work only when the caller passed a zero-length
    # name -- which no real caller does.
    return(data.frame(
      dataset = character(0),
      target = character(0),
      target_type = character(0),
      status = character(0),
      validated_at = character(0),
      run_id = character(0),
      validation_run = character(0),
      n_columnspec_errors = integer(0),
      n_rule_errors = integer(0),
      n_import_errors = integer(0),
      n_targets = integer(0),
      n_validated = integer(0),
      n_valid = integer(0),
      n_invalid = integer(0),
      n_skipped = integer(0),
      n_not_validated = integer(0),
      stringsAsFactors = FALSE
    ))
  }

  result_status <- ifelse(
    status_df$status == "validated" & !is.na(status_df$ok) & !status_df$ok,
    "failed",
    status_df$status
  )

  data.frame(
    dataset = dataset_name,
    target = status_df$table,
    target_type = status_df$target_type,
    status = result_status,
    validated_at = status_df$validated_at,
    run_id = status_df$run_id,
    validation_run = status_df$validation_run,
    n_columnspec_errors = status_df$n_columnspec_errors,
    n_rule_errors = status_df$n_rule_errors,
    n_import_errors = if (is.null(status_df$n_import_errors)) {
      NA_integer_
    } else {
      status_df$n_import_errors
    },
    n_targets = nrow(status_df),
    n_validated = sum(status_df$status == "validated", na.rm = TRUE),
    n_valid = sum(status_df$ok == TRUE, na.rm = TRUE),
    n_invalid = sum(status_df$ok == FALSE, na.rm = TRUE),
    n_skipped = sum(status_df$status == "skipped", na.rm = TRUE),
    n_not_validated = sum(status_df$status %in% c("not_validated", "outdated")),
    stringsAsFactors = FALSE
  )
}

#' @export
S7::method(results, DTADataSetTabular) <- function(x, tables = NULL) {
  status_df <- validation_status(x, tables = tables)
  dataset_name <- if (!is.null(x@id) && nzchar(x@id)) x@id else NA_character_
  dta_results_from_status(status_df, dataset_name = dataset_name)
}

#' @export
S7::method(results, DTADataSet) <- function(x, tables = NULL) {
  has_tables <- !is.null(tryCatch(x@tables, error = function(e) NULL))
  has_validation_index <- !is.null(tryCatch(x@validation_index, error = function(e) NULL))

  if (!has_tables || !has_validation_index) {
    cli::cli_abort(
      "results() requires a DTADataSet subclass with table validation state."
    )
  }

  status_df <- validation_status(x, tables = tables)
  dataset_name <- if (!is.null(x@id) && nzchar(x@id)) x@id else NA_character_
  dta_results_from_status(status_df, dataset_name = dataset_name)
}

#' @export
S7::method(results, DTA) <- function(x, datasets = NULL) {
  if (is.null(x@datasets) || length(x@datasets) == 0) {
    cli::cli_abort("DTA object has no datasets.")
  }

  target_datasets <- if (is.null(datasets)) {
    names(x@datasets)
  } else if (is.numeric(datasets)) {
    if (any(datasets < 1) || any(datasets > length(x@datasets))) {
      cli::cli_abort("Dataset index out of bounds.")
    }
    names(x@datasets)[datasets]
  } else if (is.character(datasets)) {
    missing <- setdiff(datasets, names(x@datasets))
    if (length(missing) > 0) {
      cli::cli_abort("The following dataset{?s} not found: {.field {missing}}")
    }
    datasets
  } else {
    cli::cli_abort("'datasets' must be NULL, a character vector, or a numeric vector.")
  }

  rows <- lapply(target_datasets, function(ds_name) {
    ds <- x@datasets[[ds_name]]

    if (!inherits(ds, "DTAtools::DTADataSet")) {
      return(data.frame(
        dataset = ds_name,
        target = NA_character_,
        target_type = NA_character_,
        status = "not_validated",
        validated_at = NA_character_,
        run_id = NA_character_,
        validation_run = NA_character_,
        n_columnspec_errors = NA_integer_,
        n_rule_errors = NA_integer_,
        n_import_errors = NA_integer_,
        n_targets = NA_integer_,
        n_validated = NA_integer_,
        n_valid = NA_integer_,
        n_invalid = NA_integer_,
        n_skipped = NA_integer_,
        n_not_validated = NA_integer_,
        stringsAsFactors = FALSE
      ))
    }

    results(ds)
  })

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}


#' @title Retrieve Check Messages
#' @description
#' Returns one row per validation message to support debugging workflows.
#' The output combines column spec, rule and import failures into a single
#' flat table.
#'
#' The per-cell column spec and import findings kept are capped (option
#' `DTAtools.max_errors`). Beyond the cap this table lists only the rows that
#' were kept and does not say that there are more: [results()] counts all of
#' them, and [collect_full_errors()] returns them for a streamed table.
#'
#' Methods are available for `DTA`, `DTADataSet`, and `DTADataSetTabular`.
#' @param x A `DTA`, `DTADataSet`, or `DTADataSetTabular` object.
#' @param ... Method arguments:
#'   * `tables` (`DTADataSet` and `DTADataSetTabular` methods): names or
#'     indices of the tables to report on; `NULL` for all.
#'   * `datasets` (`DTA` method): `NULL`, dataset names, or indices.
#'   * `source`: where validation details are read from, one of `"auto"`
#'     (the default), `"memory"` or `"artifact"`.
#'   * `as_tibble`: logical, default `TRUE`. Return a tibble when the
#'     `tibble` package is installed.
#' @return
#' A data.frame (or tibble when `as_tibble = TRUE` and package `tibble`
#' is installed) with columns:
#' `id` (sequential integer), `dataset`, `target`, `severity`, `source`
#' (`"columnspec"`, `"rule"` or `"import"`), `rule_id`,
#' `row`, `column`, `keyword`, `message`.
#' @examples
#' ds <- create_example_DTADataSetTabular(2)
#' ds <- check(ds, quiet = TRUE)
#' messages(ds)
#' @name messages
#' @export
messages <- S7::new_generic("messages", "x")

#' @keywords internal
dta_empty_messages <- function() {
  data.frame(
    id = integer(0),
    dataset = character(0),
    target = character(0),
    severity = character(0),
    source = character(0),
    rule_id = character(0),
    row = numeric(0),
    column = character(0),
    keyword = character(0),
    message = character(0),
    stringsAsFactors = FALSE
  )
}

#' @keywords internal
dta_attach_message_ids <- function(msgs) {
  if (is.null(msgs) || nrow(msgs) == 0) {
    return(dta_empty_messages())
  }

  msgs$id <- seq_len(nrow(msgs))
  msgs$id <- as.integer(msgs$id)
  msgs[, c("id", setdiff(names(msgs), "id")), drop = FALSE]
}

#' @keywords internal
dta_to_tibble_if_available <- function(df, as_tibble = TRUE) {
  if (!isTRUE(as_tibble)) {
    return(df)
  }

  if (requireNamespace("tibble", quietly = TRUE)) {
    return(tibble::as_tibble(df))
  }

  df
}

#' @keywords internal
dta_columnspec_messages_to_df <- function(dataset_name, table_name, details) {
  full_error <- details$columnspec_errors$full_error

  if (is.null(full_error) || nrow(full_error) == 0) {
    return(dta_empty_messages())
  }

  row_values <- if ("row" %in% names(full_error)) full_error$row else rep(NA_real_, nrow(full_error))
  col_values <- if ("column" %in% names(full_error)) full_error$column else rep(NA_character_, nrow(full_error))
  key_values <- if ("keyword" %in% names(full_error)) full_error$keyword else rep(NA_character_, nrow(full_error))
  msg_values <- if ("message" %in% names(full_error)) full_error$message else rep("column spec validation error", nrow(full_error))

  data.frame(
    dataset = rep(dataset_name, nrow(full_error)),
    target = rep(table_name, nrow(full_error)),
    severity = rep("error", nrow(full_error)),
    source = rep("columnspec", nrow(full_error)),
    rule_id = rep(NA_character_, nrow(full_error)),
    row = suppressWarnings(as.numeric(row_values)),
    column = as.character(col_values),
    keyword = as.character(key_values),
    message = as.character(msg_values),
    stringsAsFactors = FALSE
  )
}

#' @keywords internal
dta_rule_messages_to_df <- function(dataset_name, table_name, details) {
  rule_errors <- details$rule_errors

  if (is.null(rule_errors) || length(rule_errors) == 0) {
    return(dta_empty_messages())
  }

  do.call(rbind, lapply(rule_errors, function(err) {
    data.frame(
      dataset = dataset_name,
      target = table_name,
      severity = "error",
      source = "rule",
      rule_id = if (!is.null(err$id)) as.character(err$id) else NA_character_,
      row = NA_real_,
      column = NA_character_,
      keyword = NA_character_,
      message = if (!is.null(err$message)) as.character(err$message) else "rule validation error",
      stringsAsFactors = FALSE
    )
  }))
}

#' @keywords internal
dta_import_error_messages <- function(import_errors) {
  if (!is.data.frame(import_errors) || nrow(import_errors) == 0) {
    return(character(0))
  }

  reason <- as.character(import_errors$reason)
  detail <- ifelse(
    reason == "not_whole", "not a whole number",
    ifelse(reason == "out_of_range", "outside the 32-bit integer range", reason)
  )
  sprintf(
    "value '%s' in column '%s' cannot be represented as declared type '%s' (%s); imported as NA",
    as.character(import_errors$raw),
    as.character(import_errors$column),
    as.character(import_errors$declared_type),
    detail
  )
}

#' @title Import Messages for One Table
#' @description
#' Converts the import axis of one `validate_table_detailed()` result into
#' message rows.
#'
#' The returned frame carries exactly the same nine columns, in the same order,
#' as `dta_columnspec_messages_to_df()` and `dta_rule_messages_to_df()`. Two
#' populated frames with differing columns make the `rbind()` in
#' `dta_collect_messages_for_dataset()` error, so the raw offending value is
#' embedded in `message` rather than added as a column; the structured value
#' stays in `details$import_errors` and in `inspect()`.
#' @param dataset_name Character. Name of the dataset.
#' @param table_name Character. Name of the table.
#' @param details A list as returned by `validate_table_detailed()`.
#' @return A data.frame of messages, or the empty message frame.
#' @keywords internal
dta_import_messages_to_df <- function(dataset_name, table_name, details) {
  import_valid <- details$import_valid

  # Unknown (the scan stopped early) is reported, not assumed clean.
  if (is.null(import_valid) || is.na(import_valid)) {
    return(data.frame(
      dataset = dataset_name,
      target = table_name,
      severity = "warning",
      source = "import",
      rule_id = NA_character_,
      row = NA_real_,
      column = NA_character_,
      keyword = NA_character_,
      message = paste0(
        "import checking was not settled: the scan stopped early (fail_fast) ",
        "before every value was read; re-run check(force = TRUE) without fail_fast"
      ),
      stringsAsFactors = FALSE
    ))
  }

  import_errors <- details$import_errors

  if (!is.data.frame(import_errors) || nrow(import_errors) == 0) {
    return(dta_empty_messages())
  }

  data.frame(
    dataset = rep(dataset_name, nrow(import_errors)),
    target = rep(table_name, nrow(import_errors)),
    severity = rep("error", nrow(import_errors)),
    source = rep("import", nrow(import_errors)),
    rule_id = rep(NA_character_, nrow(import_errors)),
    row = suppressWarnings(as.numeric(import_errors$row)),
    column = as.character(import_errors$column),
    keyword = as.character(import_errors$reason),
    message = dta_import_error_messages(import_errors),
    stringsAsFactors = FALSE
  )
}

#' @keywords internal
dta_collect_messages_for_dataset <- function(x, tables = NULL, source = c("auto", "memory", "artifact")) {
  source <- match.arg(source)
  target_tables <- dta_table_id_to_names(x, tables)

  out <- lapply(target_tables, function(table_name) {
    entry <- x@validation_index[[table_name]]
    # "unspecified" (a spec with no columns) records no artifact and no store
    # entry, so there is nothing to collect; validation_errors() would abort.
    if (is.null(entry) || identical(entry$status, "unspecified")) {
      return(dta_empty_messages())
    }

    details <- validation_errors(x, table = table_name, source = source)

    dataset_name <- if (!is.null(x@id) && nzchar(x@id)) x@id else NA_character_

    schema_df <- dta_columnspec_messages_to_df(dataset_name, table_name, details)
    rule_df <- dta_rule_messages_to_df(dataset_name, table_name, details)
    import_df <- dta_import_messages_to_df(dataset_name, table_name, details)

    rbind(schema_df, rule_df, import_df)
  })

  if (length(out) == 0) {
    return(dta_empty_messages())
  }

  msgs <- do.call(rbind, out)
  if (is.null(msgs) || nrow(msgs) == 0) {
    return(dta_empty_messages())
  }

  msgs$row_order <- ifelse(is.na(msgs$row), Inf, msgs$row)
  msgs <- msgs[order(msgs$dataset, msgs$target, msgs$source, msgs$row_order, method = "radix"), ]
  msgs$row_order <- NULL
  rownames(msgs) <- NULL
  dta_attach_message_ids(msgs)
}

#' @export
S7::method(messages, DTADataSetTabular) <- function(
  x,
  tables = NULL,
  source = c("auto", "memory", "artifact"),
  as_tibble = TRUE
) {
  out <- dta_collect_messages_for_dataset(x, tables = tables, source = source)
  dta_to_tibble_if_available(out, as_tibble = as_tibble)
}

#' @export
S7::method(messages, DTADataSet) <- function(
  x,
  tables = NULL,
  source = c("auto", "memory", "artifact"),
  as_tibble = TRUE
) {
  has_tables <- !is.null(tryCatch(x@tables, error = function(e) NULL))
  has_validation_index <- !is.null(tryCatch(x@validation_index, error = function(e) NULL))

  if (!has_tables || !has_validation_index) {
    cli::cli_abort(
      "messages() requires a DTADataSet subclass with table validation state."
    )
  }

  out <- dta_collect_messages_for_dataset(x, tables = tables, source = source)
  dta_to_tibble_if_available(out, as_tibble = as_tibble)
}

#' @export
S7::method(messages, DTA) <- function(
  x,
  datasets = NULL,
  source = c("auto", "memory", "artifact"),
  as_tibble = TRUE
) {
  source <- match.arg(source)

  if (is.null(x@datasets) || length(x@datasets) == 0) {
    cli::cli_abort("DTA object has no datasets.")
  }

  target_datasets <- if (is.null(datasets)) {
    names(x@datasets)
  } else if (is.numeric(datasets)) {
    if (any(datasets < 1) || any(datasets > length(x@datasets))) {
      cli::cli_abort("Dataset index out of bounds.")
    }
    names(x@datasets)[datasets]
  } else if (is.character(datasets)) {
    missing <- setdiff(datasets, names(x@datasets))
    if (length(missing) > 0) {
      cli::cli_abort("The following dataset{?s} not found: {.field {missing}}")
    }
    datasets
  } else {
    cli::cli_abort("'datasets' must be NULL, a character vector, or a numeric vector.")
  }

  out <- lapply(target_datasets, function(ds_name) {
    ds <- x@datasets[[ds_name]]
    if (!inherits(ds, "DTAtools::DTADataSet")) {
      return(dta_empty_messages())
    }

    ds_messages <- messages(
      ds,
      source = source,
      as_tibble = FALSE
    )

    if (nrow(ds_messages) == 0) {
      return(ds_messages)
    }

    ds_messages$dataset <- ds_name
    ds_messages
  })

  # Metadata import errors are DTA-level, not per-dataset, so they are folded
  # in here rather than by dta_collect_messages_for_dataset(). The frame has
  # the same columns in the same order, so the rbind below is unaffected.
  if (!is.null(x@metadata)) {
    out <- c(list(dta_metadata_messages_to_df(x@metadata)), out)
  }

  if (length(out) == 0) {
    return(dta_to_tibble_if_available(dta_empty_messages(), as_tibble = as_tibble))
  }

  msgs <- do.call(rbind, out)
  if (is.null(msgs) || nrow(msgs) == 0) {
    return(dta_to_tibble_if_available(dta_empty_messages(), as_tibble = as_tibble))
  }

  msgs <- dta_attach_message_ids(msgs)
  rownames(msgs) <- NULL
  dta_to_tibble_if_available(msgs, as_tibble = as_tibble)
}


#' @title Inspect Validation Messages
#' @description
#' Displays detailed, human-friendly diagnostics for one or more validation
#' messages identified by numeric \code{id} values from \code{messages()}.
#'
#' Methods are available for \code{DTA}, \code{DTADataSet},
#' \code{DTADataSetTabular}, and \code{DTADataSetFile}.
#' @param x A \code{DTA}, \code{DTADataSet}, \code{DTADataSetTabular}, or
#'   \code{DTADataSetFile} object.
#' @param ... Additional arguments:
#'   \describe{
#'     \item{id}{Optional integer message id(s) as shown by \code{messages()}.
#'       When omitted, all messages are inspected.}
#'     \item{source}{Character. One of \code{"auto"}, \code{"memory"}, or
#'       \code{"artifact"}.}
#'     \item{as_tibble}{Logical. When \code{TRUE} and package \code{tibble} is
#'       installed, returns a tibble. Otherwise returns a base data.frame.}
#'   }
#' @return A tibble/data.frame with one or more rows per requested id.
#'   Detail fields are appended as flat columns prefixed with
#'   \code{columnspec_}, \code{context_}, \code{failing_}, \code{import_}
#'   and \code{group_violation_}. Summary fields of the validation result are
#'   added as \code{details_*} columns, and the class of the rule behind a
#'   rule message as \code{rule_definition_class}.
#'
#'   A table held lazily (streamed) is read back typed by the column
#'   specifications, as \code{check()} typed it, so the rows listed as failing
#'   and the row context are those of the same data held in memory; one pass
#'   over the table gives the row context of all the messages inspected. A rule
#'   the table cannot answer (\code{check()} reports it as "could not be
#'   evaluated") comes back as a record whose \code{failing_row_count} is
#'   \code{NA} and whose \code{why} says so: not an error, and not a count of
#'   zero.
#'
#'   The rows of a streamed table, or of a query over a dataset, are read from
#'   its files again. When a file on the local file system has been changed or
#'   removed since \code{check()} (its size or modification time differs), a message that needs
#'   a row stops \code{inspect()} with a \code{dta_delivery_changed} error; run
#'   \code{check()} again. One such table stops \code{inspect()} of every message
#'   of its dataset at once, and \code{write_validation_report()} then has no
#'   detail for that dataset; the messages of its other tables can be inspected
#'   by their \code{id}.
#' @seealso \code{\link{explain_messages}} for the same findings in plain language.
#' @usage inspect(x, ...)
#' @examples
#' ds <- check(create_example_DTADataSetTabular(2), quiet = TRUE)
#'
#' # Every message, numbered, then one of them in full.
#' messages(ds)
#' inspect(ds, id = 1)
#' @name inspect
#' @export
inspect <- S7::new_generic("inspect", "x")

# Set while check(<DTA>) runs its datasets, so they do not each repeat the
# explain_messages() hint that the DTA summary prints once.
dta_check_state <- new.env(parent = emptyenv())

#' @keywords internal
#' @title Find the Rule Definition Behind a Rule Message
#' @param x A `DTA` (the rule is looked up in `x@datasets[[dataset_name]]`) or a
#'   `DTADataSet` (used as is).
#' @param dataset_name Dataset name as reported by `messages()`.
#' @param rule_id The rule's `id`.
#' @return The rule object, or `NULL` when it cannot be resolved.
dta_find_rule_def <- function(x, dataset_name, rule_id) {
  tryCatch(
    {
      ds <- if (inherits(x, "DTAtools::DTA")) x@datasets[[dataset_name]] else x
      if (!is.null(ds) && !is.null(ds@specs)) {
        # A matrix also owns the generated row-key rule.
        for (r in dta_dataset_rules(ds)) {
          if (!is.null(r@id) && identical(r@id, rule_id)) {
            return(r)
          }
        }
      }
      NULL
    },
    error = function(e) NULL
  )
}

#' @keywords internal
#' @title Find the Column Specifications Behind a Message
#' @inheritParams dta_find_rule_def
#' @return The dataset's `DTAColumnSpecCollection`, or `NULL` when it cannot be
#'   resolved. The wording of a rule depends on the declared types of its columns.
dta_find_dataset_specs <- function(x, dataset_name) {
  tryCatch(
    {
      ds <- if (inherits(x, "DTAtools::DTA")) x@datasets[[dataset_name]] else x
      if (is.null(ds)) NULL else ds@specs
    },
    error = function(e) NULL
  )
}

#' @title Explain Validation Messages in Plain Language
#' @description
#' Prints, for every validation message, what was checked, what the value
#' should have been and what it actually was, in the same words the HTML report
#' from \code{\link{write_validation_report}} uses. Where \code{\link{messages}}
#' gives the validator's generic wording ("must be equal to one of the allowed
#' values") and \code{\link{inspect}} a wide technical table, this names the
#' allowed values and shows the offending one.
#'
#' When \code{inspect()} cannot read a dataset's detail (a streamed file that
#' was changed or removed after \code{check()}, say), the messages of that
#' dataset say so rather than claim that nothing offended or that a value is
#' missing:
#' \emph{"The offending value could not be read: "} followed by the reason, for
#' a column-spec or import finding that shows a value (a matrix header finding
#' among them), and \emph{"The offending rows could not be read: "} followed by
#' the reason, for a rule. The reason is the one of that dataset only.
#' A finding that shows no value (an absent or undeclared column, a check that
#' was not run) says what it is as usual. For a changed or removed file, what
#' \code{check()} stored still says what each column-spec or import finding
#' should have been. A delivery that cannot be read at all
#' aborts.
#' @param x A checked \code{DTA} or \code{DTADataSet} (anything
#'   \code{messages()} and \code{inspect()} accept).
#' @param id Optional integer message id(s) as shown by \code{messages()}.
#'   Default: all messages.
#' @param n Maximum number of messages to print. Use \code{Inf} for all.
#' @return Invisibly, a data.frame with one row per explained message and the
#'   columns \code{id}, \code{dataset}, \code{target}, \code{source},
#'   \code{row}, \code{column}, \code{problem}, \code{should_be} and
#'   \code{actual}.
#' @seealso \code{\link{messages}}, \code{\link{inspect}},
#'   \code{\link{write_validation_report}}
#' @examples
#' ds <- check(create_example_DTADataSetTabular(2), quiet = TRUE)
#' explain_messages(ds, n = 3)
#' @export
explain_messages <- function(x, id = NULL, n = 20) {
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 1) {
    cli::cli_abort("'n' must be a single number >= 1 (use Inf for all messages).")
  }

  msgs <- messages(x, as_tibble = FALSE)
  if (!is.null(id)) {
    msgs <- dta_get_message_rows_by_id(msgs, id)
  }
  out <- dta_explain_empty()
  if (nrow(msgs) == 0) {
    cli::cli_alert_success("No validation messages.")
    return(invisible(out))
  }

  n_more <- max(nrow(msgs) - n, 0)
  msgs <- msgs[seq_len(min(nrow(msgs), n)), , drop = FALSE]

  # One batched call, as the report does: inspect() re-collects every message
  # on each invocation. A failure is retried once per dataset, so that one
  # dataset's trouble is not told of the others; a dataset that still fails
  # falls back to the plain messages() row -- except a delivery that cannot be
  # read back: without its rows the explanation would call a value that is
  # there missing.
  isolated <- dta_inspect_isolated(x, msgs)
  inspected <- isolated$detail
  unreadable <- isolated$failures # the reason of each dataset that failed
  by_id <- if (!is.null(inspected) && nrow(inspected) > 0) {
    split(seq_len(nrow(inspected)), inspected$id)
  }

  rows <- lapply(seq_len(nrow(msgs)), function(i) {
    msg_row <- msgs[i, , drop = FALSE]
    idx <- by_id[[as.character(msg_row$id)]]
    detail <- if (is.null(idx)) msg_row else inspected[idx, , drop = FALSE]
    group <- dta_inspect_group(msg_row$dataset)
    # A rewritten or removed delivery leaves what check() stored: the record of
    # a column-spec or import finding, which names the constraint.
    if (is.null(idx) && group %in% isolated$changed &&
      as.character(msg_row$source) %in% c("columnspec", "import")) {
      ds <- if (inherits(x, "DTAtools::DTA")) x@datasets[[as.character(msg_row$dataset)]] else x
      detail <- dta_inspect_records_to_df(list(
        dta_inspect_tabular_message(ds, msg_row, context = FALSE)
      ))
    }
    rule_def <- NULL
    if (identical(as.character(msg_row$source), "rule") && !is.na(msg_row$rule_id)) {
      rule_def <- dta_find_rule_def(x, as.character(msg_row$dataset), as.character(msg_row$rule_id))
    }
    dta_explain_one(
      msg_row, detail, rule_def,
      specs = dta_find_dataset_specs(x, as.character(msg_row$dataset)),
      # only a finding whose detail is the bare messages() row is unreadable,
      # and only for the reason its own dataset failed with
      unreadable = if (is.null(idx) && group %in% names(unreadable)) {
        unreadable[[group]]
      }
    )
  })

  if (n_more > 0) {
    cli::cli_alert_info("... and {n_more} more message{?s}; use {.code n = Inf} to show all.")
  }

  invisible(do.call(rbind, rows))
}

# The key a message's dataset goes by when inspect() is retried per dataset: the
# metadata's messages (no dataset) are a group of their own.
dta_inspect_group <- function(dataset) {
  ifelse(is.na(dataset), "\001metadata", as.character(dataset))
}

#' @keywords internal
#' @title inspect() With One Dataset's Failure Kept Apart From the Others
#' @description
#' One batched `inspect()` for all of `msgs` -- the call re-collects every
#' message, so one call per message would make a report quadratic. When it
#' fails, it is retried once per dataset group (the metadata's messages on their
#' own), so that a group that cannot be read loses only its own detail. A
#' delivery that cannot be read back is not detail to lose quietly: that error
#' is raised as it is.
#' @param x A DTADataSetTabular or DTADataSetList.
#' @param msgs The `messages()` rows to inspect.
#' @return A list: `detail`, the `inspect()` rows of the groups that could be
#'   read (`NULL` when none could), `failures`, a named character vector
#'   with the reason (its trailing white space trimmed) of each group that
#'   could not, named by `dta_inspect_group()`, and `changed`, the names of
#'   those that could not because their delivery was changed or removed.
dta_inspect_isolated <- function(x, msgs) {
  failures <- character(0)
  changed <- character(0)
  detail <- tryCatch(
    inspect(x, id = msgs$id, as_tibble = FALSE),
    error = function(e) {
      if (dta_is_read_refusal(e)) {
        stop(e)
      }
      groups <- split(msgs$id, dta_inspect_group(msgs$dataset))
      parts <- lapply(names(groups), function(group) {
        tryCatch(
          inspect(x, id = groups[[group]], as_tibble = FALSE),
          error = function(e2) {
            if (dta_is_read_refusal(e2)) {
              stop(e2)
            }
            failures[[group]] <<- trimws(conditionMessage(e2))
            if (inherits(e2, "dta_delivery_changed")) {
              changed <<- c(changed, group)
            }
            NULL
          }
        )
      })
      parts <- Filter(function(p) is.data.frame(p) && nrow(p) > 0, parts)
      if (length(parts) == 0) NULL else dta_rbind_fill(unname(parts))
    }
  )
  list(detail = detail, failures = failures, changed = changed)
}

#' @keywords internal
dta_explain_empty <- function() {
  data.frame(
    id = integer(0), dataset = character(0), target = character(0),
    source = character(0), row = numeric(0), column = character(0),
    problem = character(0), should_be = character(0), actual = character(0),
    stringsAsFactors = FALSE
  )
}

#' @keywords internal
#' @title Offending Rows as Printed Lines
#' @param detail `inspect()` rows of one message.
#' @param prefix_pattern Regex selecting the columns to show (`^failing_`,
#'   `^context_` or `^group_violation_`).
#' @param max_rows Maximum number of rows to print.
#' @return Character vector of printed lines, or `NULL` when nothing was captured.
dta_explain_rows_lines <- function(detail, prefix_pattern, max_rows = 5) {
  cols <- grep(prefix_pattern, names(detail), value = TRUE)
  if (length(cols) == 0) {
    return(NULL)
  }
  sub <- unique(detail[, cols, drop = FALSE])
  names(sub) <- sub(prefix_pattern, "", names(sub))
  names(sub)[names(sub) == ".row"] <- "Row"
  sub <- sub[rowSums(!is.na(sub)) > 0, , drop = FALSE]
  if (nrow(sub) == 0) {
    return(NULL)
  }
  if ("Row" %in% names(sub)) {
    sub <- sub[, c("Row", setdiff(names(sub), "Row")), drop = FALSE]
  }
  shown <- utils::head(sub, max_rows)
  lines <- utils::capture.output(print(shown, row.names = FALSE))
  if (nrow(sub) > nrow(shown)) {
    lines <- c(lines, paste0("... ", nrow(sub) - nrow(shown), " more row(s)"))
  }
  lines
}

# Lines of the shared rule wording that .rule_summary() leaves out: the
# author's purpose and the notes on missing and non-numeric values. List items
# keep their bullet.
dta_explain_rule_info <- function(rule_def, specs = NULL) {
  if (!.rule_is(rule_def, "DTARule")) {
    return(character(0))
  }
  lines <- .rule_lines(rule_def, specs)
  lines <- lines[lines$role %in% c("purpose", "missing", "nonnumeric"), , drop = FALSE]
  vapply(seq_len(nrow(lines)), function(i) {
    if (lines$bullet[[i]]) {
      paste0("\u2022 ", lines$text[[i]])
    } else if (nzchar(lines$label[[i]])) {
      if (nzchar(lines$text[[i]])) {
        paste0(lines$label[[i]], ": ", lines$text[[i]])
      } else {
        paste0(lines$label[[i]], ":")
      }
    } else {
      lines$text[[i]]
    }
  }, character(1))
}

#' @keywords internal
#' @title Print and Return the Explanation of One Message
#' @description
#' Mirrors the type branching of `.report_inspect_panel_html()`, with
#' `html = FALSE`. Message text is only ever interpolated through local
#' variables: cli parses `{}` in the format string it is handed, so pasting a
#' data or spec value into it would evaluate that value as code.
#' @param msg_row One row of `messages()`.
#' @param detail `inspect()` rows for the same id (or `msg_row` as fallback).
#' @param rule_def Rule object or `NULL`.
#' @param specs The dataset's `DTAColumnSpecCollection`, or `NULL`: the wording
#'   of a rule's notes depends on the declared types of its columns.
#' @param unreadable The reason `inspect()` failed for the whole call, or `NULL`
#'   when it did not: a rule's offending rows and a column spec's or import's
#'   offending value are then reported as unreadable rather than as absent, and,
#'   where the record names no constraint, the finding's own message stands
#'   for it.
#' @return A one-row data.frame as described in `explain_messages()`.
dta_explain_one <- function(msg_row, detail, rule_def, specs = NULL, unreadable = NULL) {
  row1 <- detail[1, , drop = FALSE]
  type <- if ("type" %in% names(row1) && !is.na(row1[["type"]])) {
    as.character(row1[["type"]])
  } else {
    as.character(msg_row$source)
  }
  label <- switch(type,
    rule = "Rule failure",
    columnspec = "Column spec violation",
    import = "Import error",
    "Message"
  )
  if (identical(type, "rule") && !is.na(msg_row$rule_id)) {
    label <- paste0(label, " (", msg_row$rule_id, ")")
  }

  row_no <- suppressWarnings(as.numeric(msg_row$row))
  col_nm <- as.character(msg_row$column)
  where <- c(
    if (!is.na(row_no)) paste0("Row ", format(row_no, scientific = FALSE)),
    if (!is.na(col_nm)) paste0("column ", col_nm)
  )
  problem <- as.character(msg_row$message)
  problem_line <- if (length(where) > 0) {
    paste0(paste(where, collapse = ", "), ": ", problem)
  } else {
    problem
  }

  info <- character(0)
  table_lines <- NULL
  if (identical(type, "columnspec")) {
    # inspect() carries no columnspec_* detail for an undeclared column; the
    # messages() row still knows the keyword, and the sentences key off it.
    if (!"columnspec_keyword" %in% names(row1) || is.na(row1[["columnspec_keyword"]])) {
      row1[["columnspec_keyword"]] <- as.character(msg_row$keyword)
    }
    # Only the detail holds the constraint and the offending value. An absent
    # column, an undeclared one, a check that was not run have neither to show,
    # and say what they are without it.
    readable <- is.null(unreadable) ||
      row1[["columnspec_keyword"]] %in% .report_columnspec_keywords_without_value
    should_be <- if (readable || "columnspec_columnspec" %in% names(row1)) {
      .report_columnspec_expected_text(row1, html = FALSE)
    } else {
      problem
    }
    actual <- if (readable) {
      .report_columnspec_actual_text(row1, html = FALSE)
    } else {
      paste0("The offending value could not be read: ", unreadable)
    }
  } else if (identical(type, "import")) {
    should_be <- .report_import_expected_text(row1, html = FALSE)
    actual <- if (is.null(unreadable)) {
      .report_import_actual_text(row1, html = FALSE)
    } else {
      paste0("The offending value could not be read: ", unreadable)
    }
  } else if (identical(type, "rule")) {
    should_be <- .report_rule_should_be(rule_def, html = FALSE)
    info <- dta_explain_rule_info(rule_def, specs)
    if (inherits(rule_def, "DTAtools::DTARuleGroupCondition")) {
      table_lines <- c(
        dta_explain_rows_lines(detail, "^group_violation_"),
        dta_explain_rows_lines(detail, "^failing_")
      )
    } else {
      pattern <- if (any(grepl("^failing_", names(detail)))) "^failing_" else "^context_"
      table_lines <- dta_explain_rows_lines(detail, pattern)
    }
    # A rule inspect() could not count rows for (it could not be evaluated, or
    # the table is a spent stream) says why, instead of claiming that nothing
    # offended.
    count_unknown <- "failing_row_count" %in% names(row1) && is.na(row1[["failing_row_count"]]) &&
      "why" %in% names(row1) && !is.na(row1[["why"]])
    actual <- if (is.null(table_lines) && count_unknown) {
      as.character(row1[["why"]])
    } else if (is.null(table_lines) && !is.null(unreadable)) {
      paste0("The offending rows could not be read: ", unreadable)
    } else if (is.null(table_lines)) {
      "No offending rows were captured."
    } else {
      paste(table_lines, collapse = "\n")
    }
  } else {
    should_be <- problem
    actual <- "(see technical detail via inspect())"
  }

  header <- paste0(
    "#", msg_row$id, " | ", msg_row$dataset, " / ", msg_row$target, " | ", label
  )
  cli::cli_rule(left = "{header}")
  cli::cli_text("{problem_line}")
  for (line in info) {
    cli::cli_alert_info("{line}")
  }
  cli::cli_alert_success("Should be: {should_be}")
  if (is.null(table_lines)) {
    cli::cli_alert_danger("Actual: {actual}")
  } else {
    cli::cli_alert_danger("Actual:")
    cli::cli_verbatim(table_lines)
  }

  data.frame(
    id = as.integer(msg_row$id),
    dataset = as.character(msg_row$dataset),
    target = as.character(msg_row$target),
    source = as.character(msg_row$source),
    row = row_no,
    column = col_nm,
    problem = problem,
    should_be = should_be,
    actual = actual,
    stringsAsFactors = FALSE
  )
}

#' @keywords internal
dta_validate_inspect_ids <- function(id) {
  if (!is.numeric(id) || length(id) < 1 || any(is.na(id)) || any(id < 1)) {
    cli::cli_abort("'id' must be one or more positive numeric values.")
  }

  as.integer(id)
}

#' @keywords internal
dta_get_message_rows_by_id <- function(msgs, id) {
  ids <- if (missing(id) || is.null(id) || length(id) == 0) {
    as.integer(msgs$id)
  } else {
    dta_validate_inspect_ids(id)
  }

  if (length(ids) == 0) {
    return(msgs[0, , drop = FALSE])
  }

  missing_ids <- setdiff(unique(ids), msgs$id)
  if (length(missing_ids) > 0) {
    cli::cli_abort("Message id{?s} not found: {.field {missing_ids}}")
  }

  rows <- lapply(ids, function(one_id) {
    hit <- msgs[msgs$id == one_id, , drop = FALSE]
    hit[1, , drop = FALSE]
  })

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' @keywords internal
dta_recycle_df_rows <- function(df, n) {
  if (is.null(df) || nrow(df) == 0) {
    return(data.frame(row.names = seq_len(n)))
  }

  idx <- rep(seq_len(nrow(df)), length.out = n)
  out <- df[idx, , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' @keywords internal
dta_rbind_fill <- function(dfs) {
  if (length(dfs) == 0) {
    return(data.frame(stringsAsFactors = FALSE))
  }

  all_names <- unique(unlist(lapply(dfs, names), use.names = FALSE))
  # rbind() takes a column's class from the first frame. A frame that lacks a
  # column gets an NA of the type the column has elsewhere, or a later date or
  # time of day turns into a number. Where text, a date, a time or a factor
  # meets another type, the column is text.
  fill <- lapply(stats::setNames(all_names, all_names), function(nm) {
    held <- Filter(Negate(is.null), lapply(dfs, .subset2, nm))
    if (length(unique(lapply(held, class))) == 1L) {
      held[[1]][NA_integer_]
    } else if (any(vapply(held, function(x) is.object(x) || is.character(x), logical(1)))) {
      NA_character_
    } else {
      NA
    }
  })
  filled <- lapply(dfs, function(df) {
    for (nm in all_names) {
      if (!nm %in% names(df)) {
        df[[nm]] <- fill[[nm]][rep(1L, nrow(df))]
      } else if (is.character(fill[[nm]]) && !is.character(df[[nm]])) {
        # A number reads here as it does in a column of numbers.
        values <- df[[nm]]
        df[[nm]] <- vapply(seq_along(values), function(i) {
          if (is.na(values[i])) NA_character_ else .report_cell_text(values[i])
        }, character(1))
      }
    }
    df <- df[, all_names, drop = FALSE]
    rownames(df) <- NULL
    df
  })

  out <- do.call(rbind, filled)
  rownames(out) <- NULL
  out
}

#' @keywords internal
dta_value_to_text <- function(x) {
  if (is.null(x)) {
    return(NA_character_)
  }

  if (length(x) == 0) {
    return(NA_character_)
  }

  if (is.atomic(x) && length(x) == 1) {
    return(as.character(x))
  }

  if (is.atomic(x)) {
    return(paste(as.character(x), collapse = ","))
  }

  if (is.data.frame(x)) {
    return(paste(utils::capture.output(utils::str(x, give.attr = FALSE)), collapse = " "))
  }

  paste(utils::capture.output(utils::str(x, give.attr = FALSE)), collapse = " ")
}

#' @keywords internal
dta_group_violations_to_df <- function(violations) {
  if (is.null(violations) || length(violations) == 0) {
    return(NULL)
  }
  data.frame(
    group = vapply(violations, function(v) as.character(v$group %||% ""), character(1)),
    constraint = vapply(violations, function(v) as.character(v$constraint_id %||% ""), character(1)),
    message = vapply(violations, function(v) as.character(v$message %||% ""), character(1)),
    rows = vapply(violations, function(v) {
      r <- v$rows
      if (length(r) == 0) {
        return("")
      }
      formatted <- dta_format_group_rows(sort(unique(r)), length(r), 30L)
      # For streaming results, v$rows holds only a head; flag truncated output.
      if (isTRUE(v$rows_truncated)) {
        paste0(formatted, " (+more)")
      } else {
        formatted
      }
    }, character(1)),
    stringsAsFactors = FALSE
  )
}

#' @keywords internal
dta_simplify_df_columns <- function(df) {
  if (is.null(df) || !is.data.frame(df) || ncol(df) == 0) {
    return(df)
  }

  out <- lapply(df, function(col) {
    is_simple_atomic <- is.atomic(col) && is.null(dim(col))
    if (is_simple_atomic) {
      return(col)
    }

    vapply(as.list(col), dta_value_to_text, character(1))
  })

  out <- as.data.frame(out, stringsAsFactors = FALSE, optional = TRUE)
  names(out) <- names(df)
  rownames(out) <- NULL
  out
}

#' @keywords internal
dta_flatten_inspect_record <- function(record) {
  detail_sources <- list(
    columnspec = record$columnspec_matches,
    context = record$row_context,
    failing = record$failing_rows_preview,
    import = record$import_matches,
    group_violation = dta_group_violations_to_df(record$group_violation_details)
  )

  detail_rows <- vapply(detail_sources, function(x) {
    if (is.data.frame(x)) nrow(x) else 0L
  }, integer(1))

  out_n <- max(1L, detail_rows)

  base_names <- setdiff(names(record), c("columnspec_matches", "row_context", "failing_rows_preview", "import_matches", "rule_definition", "details", "group_violation_details"))
  base <- as.data.frame(lapply(record[base_names], function(x) {
    if (is.null(x)) NA else x
  }), stringsAsFactors = FALSE, optional = TRUE)
  base <- base[rep(1L, out_n), , drop = FALSE]
  rownames(base) <- NULL

  detail_df <- lapply(names(detail_sources), function(prefix) {
    df <- detail_sources[[prefix]]
    if (!is.data.frame(df) || ncol(df) == 0) {
      return(data.frame(row.names = seq_len(out_n)))
    }

    df <- dta_simplify_df_columns(df)
    df <- dta_recycle_df_rows(df, out_n)
    names(df) <- paste0(prefix, "_", names(df))
    df
  })

  extra <- data.frame(row.names = seq_len(out_n))
  if (!is.null(record$rule_definition)) {
    extra$rule_definition_class <- paste(class(record$rule_definition), collapse = ",")
  }
  if (is.list(record$details)) {
    details <- record$details
    if (!is.null(details$ok)) extra$details_ok <- isTRUE(details$ok)
    if (!is.null(details$columnspec_valid)) extra$details_columnspec_valid <- isTRUE(details$columnspec_valid)
    if (!is.null(details$rules_valid)) extra$details_rules_valid <- isTRUE(details$rules_valid)
    # NA ("unknown") must stay NA here: isTRUE()
    # would report it as FALSE and invent a failure that was never observed.
    if (!is.null(details$import_valid)) {
      extra$details_import_valid <- if (is.na(details$import_valid)) NA else isTRUE(details$import_valid)
    }
    # dta_narrow_count(), not as.integer(): these two counts are uncapped, so a
    # dirty enough file pushes them past the integer range, and coercing there
    # would put back the `NA` the counters were widened to avoid -- losing the
    # count in `inspect()` output rather than in the verdict. `n_rule_errors` is
    # a count of failing rules, bounded by the spec, so it stays an integer.
    if (!is.null(details$n_columnspec_errors)) extra$details_n_columnspec_errors <- dta_narrow_count(details$n_columnspec_errors)
    if (!is.null(details$n_rule_errors)) extra$details_n_rule_errors <- as.integer(details$n_rule_errors)
    if (!is.null(details$n_import_errors)) extra$details_n_import_errors <- dta_narrow_count(details$n_import_errors)
  }
  if (ncol(extra) > 0) {
    extra <- extra[rep(1L, out_n), , drop = FALSE]
  }

  out <- cbind(base, do.call(cbind, detail_df), extra)
  rownames(out) <- NULL
  out
}

#' @keywords internal
dta_inspect_records_to_df <- function(records) {
  if (length(records) == 0) {
    return(data.frame(stringsAsFactors = FALSE))
  }

  flattened <- lapply(records, dta_flatten_inspect_record)
  dta_rbind_fill(flattened)
}

#' @keywords internal
dta_rule_failure_row_indices <- function(rule, df) {
  if (inherits(rule, "DTAtools::DTARuleColRange")) {
    col <- rule@columns[[1]]
    # The refusal rule_check_range() makes, with its class: a rule the table
    # cannot answer is not a rule with no failing rows. dta_inspect_tabular_message()
    # turns it into a finding.
    if (!col %in% names(df)) {
      cli::cli_abort(
        "Column '{col}' not found in table.",
        class = "dta_rule_not_applicable"
      )
    }

    lower <- if (length(rule@min) > 0) rule@min[1] else -Inf
    upper <- if (length(rule@max) > 0) rule@max[1] else Inf
    # This must reproduce rule_check_range() exactly. The two carried the same
    # defect independently -- `as.numeric()` on a factor read its level codes,
    # and `!is.na(values)` waved an unconvertible value through -- and any
    # divergence makes messages() report N violated rows while inspect() shows
    # failing_row_count = 0.
    converted <- dta_as_numeric_strict(df[[col]])
    mask <- ((converted$values < lower | converted$values > upper) %in% TRUE) |
      converted$unconvertible
    return(which(mask))
  }

  if (inherits(rule, "DTAtools::DTARuleColUnique")) {
    cols <- rule@columns
    missing_cols <- setdiff(cols, names(df))
    if (length(missing_cols) > 0) {
      cli::cli_abort(
        "Column{?s} not found in table: {paste(missing_cols, collapse = ', ')}",
        class = "dta_rule_not_applicable"
      )
    }

    dup_mask <- duplicated(df[, cols, drop = FALSE]) | duplicated(df[, cols, drop = FALSE], fromLast = TRUE)
    return(which(dup_mask))
  }

  if (inherits(rule, "DTAtools::DTARuleColCondition")) {
    # Deliberately the same call rule_check_col_condition() makes, so the row
    # preview and the reported violation count can never disagree.
    return(which(dta_condition_violated(rule, df) %in% TRUE))
  }

  if (inherits(rule, "DTAtools::DTARuleGroupCondition")) {
    # A grouped constraint fails for a *group*, not for a row, so the rows come
    # from the violation records the check itself built. Re-running the check is
    # what keeps the two in step; there is no cheaper mask to reproduce. A
    # condition it cannot evaluate propagates, like the other three kinds.
    result <- rule_check_group_condition(rule, df)
    if (isTRUE(result$valid)) {
      return(integer(0))
    }

    rows <- unlist(lapply(result$details, function(v) v$rows), use.names = FALSE)
    return(sort(unique(rows)))
  }

  # "No failing rows" would read as a pass for a rule nothing here can apply.
  cli::cli_abort(
    "The failing rows of this kind of rule cannot be listed.",
    class = "dta_rule_not_applicable"
  )
}

#' @keywords internal
dta_build_inspect_row_context <- function(table_df, msg_row) {
  # A frame read for chosen rows carries their numbers in `.row`: row k of the
  # table is then not row k of the frame. A frame read from the top is.
  at <- if (".row" %in% names(table_df)) match(msg_row$row, table_df$.row) else msg_row$row
  if (is.na(msg_row$row) || msg_row$row < 1 || is.na(at) || at > nrow(table_df)) {
    return(NULL)
  }

  shown <- setdiff(names(table_df), ".row")
  useful_cols <- c("SUBJECT_ID", "VISIT", msg_row$column)
  useful_cols <- useful_cols[useful_cols %in% shown]
  if (length(useful_cols) == 0) {
    useful_cols <- shown[seq_len(min(6, length(shown)))]
  }

  out <- table_df[at, useful_cols, drop = FALSE]
  out$.row <- msg_row$row
  out[, c(".row", setdiff(names(out), ".row")), drop = FALSE]
}

#' @keywords internal
dta_filter_columnspec_matches <- function(columnspec_full, msg_row) {
  if (is.null(columnspec_full) || nrow(columnspec_full) == 0) {
    return(columnspec_full)
  }

  columnspec_full <- as.data.frame(columnspec_full)
  work <- columnspec_full

  apply_filter <- function(df, field, value) {
    if (is.null(df) || nrow(df) == 0 || !field %in% names(df)) {
      return(df)
    }

    # A missing value selects the rows whose field is missing too, rather than
    # comparing with NA (which matched nothing, or every row via NA subsetting).
    if (length(value) == 1 && is.na(value)) {
      return(df[is.na(df[[field]]), , drop = FALSE])
    }

    if (is.numeric(value)) {
      return(df[!is.na(df[[field]]) & df[[field]] == value, , drop = FALSE])
    }

    value_chr <- as.character(value)
    if (length(value_chr) == 0 || !nzchar(value_chr)) {
      return(df)
    }

    field_chr <- as.character(df[[field]])
    df[!is.na(field_chr) & field_chr == value_chr, , drop = FALSE]
  }

  candidates <- list(
    list(field = "row", value = suppressWarnings(as.numeric(msg_row$row))),
    list(field = "column", value = msg_row$column),
    list(field = "keyword", value = msg_row$keyword),
    list(field = "message", value = msg_row$message)
  )

  for (cand in candidates) {
    next_work <- apply_filter(work, cand$field, cand$value)
    if (nrow(next_work) > 0) {
      work <- next_work
    }
  }

  if (nrow(work) > 0) {
    return(work)
  }

  key_work <- columnspec_full
  key_candidates <- list(
    list(field = "keyword", value = msg_row$keyword),
    list(field = "message", value = msg_row$message)
  )
  for (cand in key_candidates) {
    next_work <- apply_filter(key_work, cand$field, cand$value)
    if (nrow(next_work) > 0) {
      key_work <- next_work
    }
  }

  if (nrow(key_work) > 0) {
    return(key_work)
  }

  row_work <- apply_filter(columnspec_full, "row", suppressWarnings(as.numeric(msg_row$row)))
  if (nrow(row_work) > 0) {
    return(row_work)
  }

  columnspec_full
}

#' @keywords internal
dta_filter_import_matches <- function(import_errors, msg_row) {
  if (!is.data.frame(import_errors) || nrow(import_errors) == 0) {
    return(NULL)
  }

  keep <- rep(TRUE, nrow(import_errors))

  msg_row_no <- suppressWarnings(as.numeric(msg_row$row))
  if (length(msg_row_no) == 1 && !is.na(msg_row_no) && "row" %in% names(import_errors)) {
    keep <- keep & suppressWarnings(as.numeric(import_errors$row)) == msg_row_no
  }

  msg_col <- as.character(msg_row$column)
  if (length(msg_col) == 1 && !is.na(msg_col) && "column" %in% names(import_errors)) {
    keep <- keep & as.character(import_errors$column) == msg_col
  }

  hits <- import_errors[keep %in% TRUE, , drop = FALSE]
  rownames(hits) <- NULL

  if (nrow(hits) == 0) {
    return(import_errors)
  }

  hits
}

#' @title Table Frame for Inspection, Bounded and Column-Limited
#' @description
#' `dta_inspect_tabular_message()` used to call
#' `as.data.frame(x@tables[[table_name]])` unconditionally, which for a
#' streamed table materialises the whole delivery -- everything `check()` was
#' streaming specifically to avoid -- just to show one row of context. This
#' collects only what a preview actually needs: a column subset and,
#' when supplied, the first `max_row` rows.
#'
#' A table already in memory is untouched: `as.data.frame()`, exactly as
#' before. A `RecordBatchReader` cannot be safely re-read -- it is one-shot,
#' and the scan `check()` ran may already have consumed it -- so this returns
#' `NULL` rather than reading (and thereby destroying) whatever is left of it.
#' Any other lazy source (`Dataset`, `arrow_dplyr_query`) is scanned fresh,
#' which is safe to repeat, through the same ordered record-batch reader the
#' validation scan numbers its rows from.
#' @param tbl A table representation, as held in `x@tables[[table_name]]`.
#' @param columns Character, or `NULL` for every column.
#' @param max_row Numeric, or `NULL`/non-finite for no row bound. When finite
#'   and positive, only the first `max_row` rows are read, so row `k` of the
#'   returned frame stays row `k` of the underlying table.
#' @param rows Numeric row numbers, or `NULL`. When given, the table is read once,
#'   up to the last of them, and only those rows are returned, each carrying its
#'   own row number in a `.row` column: a frame of the rows many messages are
#'   about costs one scan, where a frame per message cost one scan each and
#'   made a report of N messages over R rows O(N * R). `max_row` is then
#'   ignored.
#' @param specs A `DTAColumnSpecCollection`, or `NULL`. A lazily held table is
#'   untouched text: the scan types each batch by the specs before a rule or a
#'   column check sees it, so a frame read for `inspect()` is typed the same way
#'   (see [dta_coerce_table_to_specs()]), or it would show a value the verdict
#'   never saw -- "abc" where the check read `NA`, "1.50" and "1.5" as two
#'   values where it read one. A table in memory was typed when it was loaded,
#'   so this changes nothing for it. `NULL` leaves the text as read.
#' @param validated The source signal `check()` recorded for the table, or
#'   `NULL`. A table whose files no longer give that signal is refused with a
#'   `dta_delivery_changed` error (see [dta_refuse_changed_delivery()]).
#' @return A data.frame, or `NULL` when `tbl` cannot be safely re-read.
#' @keywords internal
dta_inspect_table_frame <- function(tbl, columns = NULL, max_row = NULL, specs = NULL, rows = NULL,
                                    validated = NULL) {
  dta_assert_table_attached(tbl)
  if (!dta_table_is_lazy(tbl)) {
    return(as.data.frame(tbl))
  }

  if (inherits(tbl, "RecordBatchReader")) {
    return(NULL)
  }

  # The table is read again from its files. What a rewritten or removed file
  # holds now is not what the findings are about.
  tbl <- dta_restore_copy(tbl)
  dta_refuse_changed_delivery(tbl, validated)

  frame <- dta_read_lazy_frame(tbl, columns = columns, max_row = max_row, rows = rows)
  if (is.null(specs)) {
    return(frame)
  }
  # The scan hands the declared-numeric columns the reader pinned to text to the
  # import typing, and the typing hands back the typed frame; the issues it
  # records are the scan's business, not this frame's.
  dta_coerce_table_to_specs(dta_replace_unspecified_columns(frame), specs)$table
}

#' @title Read Rows of a Lazily Held Table, as Text
#' @description
#' The read half of [dta_inspect_table_frame()]: the same ordered Scanner ->
#' RecordBatchReader the validation scan numbers its rows from, narrowed to
#' `columns` and, when `max_row` is finite and positive, stopped after the first
#' `max_row` rows. Bytes that are not valid in the file's encoding stop it with
#' `dta_encoding_invalid`, as they stop the load and the scan, instead of with
#' Arrow's own error.
#' @inheritParams dta_inspect_table_frame
#' @return A data.frame.
#' @keywords internal
dta_read_lazy_frame <- function(tbl, columns = NULL, max_row = NULL, rows = NULL) {
  dta_with_read_refusals(
    dta_read_lazy_frame_unguarded(tbl, columns = columns, max_row = max_row, rows = rows),
    path = dta_single_source_file(tbl)
  )
}

dta_read_lazy_frame_unguarded <- function(tbl, columns = NULL, max_row = NULL, rows = NULL) {
  query <- tbl
  if (!is.null(columns) && length(columns) > 0) {
    # dta_build_inspect_row_context() falls back to the first six columns when
    # none of the ones it wants exist; select those here so a lazy table gets
    # the same fallback rather than an empty frame.
    available <- names(tbl)
    if (!any(columns %in% available)) {
      columns <- available[seq_len(min(6, length(available)))]
    }
    query <- dplyr::select(query, dplyr::any_of(columns))
  }
  # Read through the same ordered Scanner -> RecordBatchReader the validation
  # engine numbers its rows from (dta_validate_table_stream()), so row `k`
  # here is the row `k` a message reports. `head()` on a Dataset promises no
  # order across batches, so it was a different reader that merely agreed
  # on small inputs. The bounded case stops at the first `max_row` rows.
  # Counted against the table, not the query over its columns.
  reader <- dta_counted_reader(query, of = tbl)
  if (!is.null(rows)) {
    return(dta_read_rows_from_reader(reader, rows))
  }
  if (is.null(max_row) || !is.finite(max_row) || max_row <= 0) {
    return(as.data.frame(as.data.frame(reader$read_table())))
  }

  batches <- list()
  n <- 0
  while (n < max_row) {
    batch <- reader$read_next_batch()
    if (is.null(batch)) {
      break
    }
    batches[[length(batches) + 1L]] <- as.data.frame(batch)
    n <- n + nrow(batches[[length(batches)]])
  }
  if (length(batches) == 0) {
    # Nothing to read: the empty table still carries the columns.
    return(as.data.frame(as.data.frame(reader$read_table())))
  }
  out <- as.data.frame(do.call(rbind, batches))
  out <- out[seq_len(min(nrow(out), max_row)), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' @title Pick Given Rows Out of a Record Batch Reader in One Pass
#' @description
#' Reads `reader` batch by batch, up to the last of `rows`, and keeps only those
#' rows -- chosen inside Arrow, so the batches never become R vectors whole.
#' Numbers rows from 1 across batches, as the validation scan does.
#' @param reader An `arrow::RecordBatchReader`, positioned at the start.
#' @param rows Numeric row numbers.
#' @return A data.frame of the rows that exist, in table order, with their row
#'   numbers in `.row`; zero rows, with the columns, when none does.
#' @keywords internal
dta_read_rows_from_reader <- function(reader, rows) {
  rows <- sort(unique(as.numeric(rows)))
  last <- max(rows)
  kept <- list()
  offset <- 0
  while (offset < last) {
    batch <- reader$read_next_batch()
    if (is.null(batch)) {
      break
    }
    n <- batch$num_rows
    in_batch <- rows[rows > offset & rows <= offset + n]
    if (length(in_batch) > 0) {
      picked <- as.data.frame(batch$Take(arrow::Array$create(as.integer(in_batch - offset - 1))))
      picked$.row <- in_batch
      kept[[length(kept) + 1L]] <- picked
    }
    offset <- offset + n
  }
  if (length(kept) == 0) {
    empty <- as.data.frame(arrow::arrow_table(schema = reader$schema))
    empty$.row <- numeric(0)
    return(empty)
  }
  out <- do.call(rbind, kept)
  rownames(out) <- NULL
  out
}

#' @title Columns a Rule's Inspection Needs
#' @description
#' The columns `dta_inspect_tabular_message()` must load to recompute a rule's
#' failing rows and build its preview: the rule's own target column(s) (a
#' group condition's `group_by` and condition columns for that rule type),
#' plus `SUBJECT_ID`/`VISIT`, which the preview always tries to show for
#' context. Requesting only these keeps a lazily-held table from being pulled
#' into memory in full just to inspect one message.
#' @param rule_def A rule object, or `NULL` when the rule could not be
#'   resolved.
#' @return Character. Deduplicated column names.
#' @keywords internal
dta_inspect_rule_needed_columns <- function(rule_def) {
  rule_cols <- if (is.null(rule_def)) {
    character(0)
  } else if (inherits(rule_def, "DTAtools::DTARuleGroupCondition")) {
    cond_cols <- unique(unlist(lapply(rule_def@conditions, names), use.names = FALSE))
    c(rule_def@group_by %||% character(0), cond_cols)
  } else if (inherits(rule_def, "DTAtools::DTARuleColRange")) {
    rule_def@columns
  } else if (inherits(rule_def, "DTAtools::DTARuleColUnique")) {
    dta_unique_columns(rule_def)
  } else if (inherits(rule_def, "DTAtools::DTARuleColCondition")) {
    c(names(rule_def@condition), names(rule_def@then))
  } else {
    character(0)
  }

  unique(c(rule_cols, "SUBJECT_ID", "VISIT"))
}

#' @keywords internal
dta_inspect_tabular_message <- function(x, msg_row, source = c("auto", "memory", "artifact"),
                                        row_frames = list(), context = TRUE) {
  source <- match.arg(source)
  table_name <- as.character(msg_row$target)
  details <- validation_errors(x, table = table_name, source = source)
  raw_table <- x@tables[[table_name]]

  out <- list(
    id = as.integer(msg_row$id),
    dataset = as.character(msg_row$dataset),
    target = table_name,
    source = as.character(msg_row$source),
    severity = as.character(msg_row$severity),
    headline = sprintf("[%s/%s] %s", msg_row$dataset, table_name, msg_row$message),
    message = as.character(msg_row$message)
  )

  # Both branches below build a row context for exactly one row (msg_row$row),
  # so only that row -- and only the columns dta_build_inspect_row_context()
  # can use -- is ever requested from a lazily-held table. Without a row to
  # show, there is nothing worth reading: dta_build_inspect_row_context()
  # would return NULL anyway, so the read is skipped rather than materialising
  # (or scanning) the table for no reason.
  msg_row_no <- suppressWarnings(as.numeric(msg_row$row))
  # `context = FALSE` reads no table: what check() stored, without the rows.
  has_row <- context && length(msg_row_no) == 1 && !is.na(msg_row_no) && msg_row_no >= 1

  if (identical(as.character(msg_row$source), "columnspec")) {
    columnspec_full <- details$columnspec_errors$full_error
    schema_match <- dta_filter_columnspec_matches(columnspec_full, msg_row)

    row_cols <- dta_inspect_row_columns(msg_row$column)
    table_df <- if (has_row) {
      dta_inspect_context_frame(x, raw_table, table_name, row_cols, msg_row_no, row_frames)
    } else {
      NULL
    }

    out$type <- "columnspec"
    out$why <- "Column values violate JSON schema constraints (type/value/length/required)."
    if (has_row && is.null(table_df)) {
      out$why <- paste(
        out$why,
        "Row context is unavailable: the table is a one-shot stream already consumed by validation."
      )
    }
    out$row_context <- if (is.null(table_df)) NULL else dta_build_inspect_row_context(table_df, msg_row)
    out$columnspec_matches <- utils::head(schema_match, 20)
    return(out)
  }

  # Without an explicit branch an import message would fall through to the rule
  # branch below, look up rule_id = NA, and return a nonsense record.
  if (identical(as.character(msg_row$source), "import")) {
    row_cols <- dta_inspect_row_columns(msg_row$column)
    table_df <- if (has_row) {
      dta_inspect_context_frame(x, raw_table, table_name, row_cols, msg_row_no, row_frames)
    } else {
      NULL
    }

    out$type <- "import"
    out$why <- paste(
      "A value could not be represented in the column's declared type,",
      "so the typed column holds NA and the raw value was kept."
    )
    if (has_row && is.null(table_df)) {
      out$why <- paste(
        out$why,
        "Row context is unavailable: the table is a one-shot stream already consumed by validation."
      )
    }
    out$row_context <- if (is.null(table_df)) NULL else dta_build_inspect_row_context(table_df, msg_row)
    out$import_matches <- utils::head(
      dta_filter_import_matches(details$import_errors, msg_row),
      20
    )
    return(out)
  }

  rule_id <- as.character(msg_row$rule_id)
  rules_list <- tryCatch(dta_dataset_rules(x), error = function(e) NULL)
  if (is.null(rules_list)) {
    rules_list <- list()
  }
  rule_idx <- which(vapply(rules_list, function(r) identical(r@id, rule_id), logical(1)))
  rule_def <- if (length(rule_idx) > 0) rules_list[[rule_idx[[1]]]] else NULL

  is_group_condition <- !is.null(rule_def) && inherits(rule_def, "DTAtools::DTARuleGroupCondition")

  # Failing rows are recomputed from the table, not read off `details`, so
  # there is no row bound to apply here (unlike the columnspec/import
  # branches above): the whole table -- narrowed to the columns this rule
  # actually reads -- has to be scanned regardless.
  table_df <- if (!is.null(rule_def)) {
    dta_inspect_table_frame(
      raw_table,
      columns = dta_inspect_rule_needed_columns(rule_def),
      specs = x@specs,
      validated = x@validation_index[[table_name]]$source_signal
    )
  } else {
    NULL
  }

  if (!is.null(rule_def) && is.null(table_df)) {
    out$type <- "rule"
    out$why <- paste(
      if (is_group_condition) {
        "A group-level constraint was violated: within one or more groups of rows, conditions that must be mutually exclusive co-occur, or a required follow-on condition is absent."
      } else {
        "Rule logic found rows that violate IF/THEN, range, or uniqueness constraints."
      },
      "Failing rows are unavailable: the table is a one-shot stream already consumed by validation."
    )
    out$rule_id <- rule_id
    out$rule_definition <- rule_def
    out$failing_row_count <- NA_integer_
    out$failing_rows_preview <- NULL
    out$group_violation_details <- NULL
    return(out)
  }

  # A rule the table cannot answer -- check() reported "could not be evaluated"
  # -- is a finding about the rule, not a reason to stop describing the others,
  # and not "no failing rows", which reads as a pass. The count is unknown.
  failing_rows <- if (!is.null(rule_def)) {
    tryCatch(
      dta_rule_failure_row_indices(rule_def, table_df),
      dta_rule_not_applicable = function(cnd) NULL
    )
  } else {
    integer(0)
  }

  if (is.null(failing_rows)) {
    out$type <- "rule"
    out$why <- paste(
      "The rule could not be evaluated against this table, so no row can be named as failing.",
      "The message above gives the reason."
    )
    out$rule_id <- rule_id
    out$rule_definition <- rule_def
    out$failing_row_count <- NA_integer_
    out$failing_rows_preview <- NULL
    out$group_violation_details <- NULL
    return(out)
  }

  row_preview <- NULL
  group_violation_details <- NULL

  if (length(failing_rows) > 0) {
    # Group condition rules show ALL failing rows and include all involved columns.
    preview_rows <- if (is_group_condition) failing_rows else utils::head(failing_rows, 10)

    if (is_group_condition) {
      preview_cols <- rule_def@group_by %||% c("SUBJECT_ID", "VISIT")
      # Add all columns referenced in any condition.
      cond_cols <- unique(unlist(lapply(rule_def@conditions, names), use.names = FALSE))
      preview_cols <- c(preview_cols, cond_cols)
    } else {
      preview_cols <- c("SUBJECT_ID", "VISIT")
      if (!is.null(rule_def) && inherits(rule_def, "DTAtools::DTARuleColRange")) {
        preview_cols <- c(preview_cols, rule_def@columns[[1]])
      } else if (!is.null(rule_def) && inherits(rule_def, "DTAtools::DTARuleColUnique")) {
        preview_cols <- c(preview_cols, rule_def@columns)
      } else if (!is.null(rule_def) && inherits(rule_def, "DTAtools::DTARuleColCondition")) {
        preview_cols <- c(preview_cols, names(rule_def@condition), names(rule_def@then))
      }
    }

    preview_cols <- unique(preview_cols[preview_cols %in% names(table_df)])
    if (length(preview_cols) == 0) {
      preview_cols <- names(table_df)[seq_len(min(6, ncol(table_df)))]
    }

    row_preview <- table_df[preview_rows, preview_cols, drop = FALSE]
    row_preview$.row <- preview_rows
    row_preview <- row_preview[, c(".row", setdiff(names(row_preview), ".row")), drop = FALSE]
  }

  # For group condition rules, also store per-violation structured detail so the
  # Shiny inspect view can render a richer breakdown by group/constraint.
  if (is_group_condition) {
    gc_result <- tryCatch(
      rule_check_group_condition(rule_def, table_df),
      error = function(e) NULL
    )
    if (!is.null(gc_result) && !isTRUE(gc_result$valid)) {
      group_violation_details <- gc_result$details
    }
  }

  out$type <- "rule"
  out$why <- if (is_group_condition) {
    "A group-level constraint was violated: within one or more groups of rows, conditions that must be mutually exclusive co-occur, or a required follow-on condition is absent."
  } else if (!is.null(rule_def) && inherits(rule_def, "DTAtools::DTARuleColUnique")) {
    # The rule's message counts the repeats beyond the first row of each key;
    # the failing rows are every member of a duplicate set, so the two counts
    # differ by one per set. Say so rather than let them read as a contradiction.
    "Rows share the same key values. Every row of a duplicate set is listed as failing, while the violation message counts only the repeats beyond the first row of each set."
  } else {
    "Rule logic found rows that violate IF/THEN, range, or uniqueness constraints."
  }
  out$rule_id <- rule_id
  out$rule_definition <- rule_def
  out$failing_row_count <- length(failing_rows)
  out$failing_rows_preview <- row_preview
  out$group_violation_details <- group_violation_details
  out
}

#' @export
S7::method(inspect, DTADataSetTabular) <- function(
  x,
  id = NULL,
  source = c("auto", "memory", "artifact"),
  as_tibble = TRUE
) {
  source <- match.arg(source)
  msgs <- messages(x, source = source, as_tibble = FALSE)
  msg_rows <- dta_get_message_rows_by_id(msgs, id)

  row_frames <- dta_inspect_row_frames(x, msg_rows)
  records <- lapply(seq_len(nrow(msg_rows)), function(i) {
    dta_inspect_tabular_message(x, msg_rows[i, , drop = FALSE], source = source, row_frames = row_frames)
  })

  out <- dta_inspect_records_to_df(records)
  dta_to_tibble_if_available(out, as_tibble = as_tibble)
}

#' @title The Columns a Message's Row Context Asks For
#' @param column The column of a `messages()` row; `NA` for a finding about no
#'   column.
#' @return `SUBJECT_ID`, `VISIT` and the column, without missing or empty names.
#' @keywords internal
dta_inspect_row_columns <- function(column) {
  wanted <- unique(c("SUBJECT_ID", "VISIT", as.character(column)))
  wanted[!is.na(wanted) & nzchar(wanted)]
}

#' @title The Columns a Row Context Shows of a Table
#' @description
#' Those of `row_cols` the table has, and its first six columns when it has none
#' of them -- a missing column's `required` finding in a table with no
#' `SUBJECT_ID` or `VISIT`. The one rule the per-message read, the shared read
#' and the preview of a table in memory all follow.
#' @param row_cols The columns a message asks for.
#' @param available The table's column names.
#' @return Character.
#' @keywords internal
dta_inspect_shown_columns <- function(row_cols, available) {
  shown <- row_cols[row_cols %in% available]
  if (length(shown) == 0) {
    shown <- utils::head(available, 6L)
  }
  shown
}

#' @title The Frame a Message's Row Context Is Taken From
#' @description
#' The frame the messages of a table share (see [dta_inspect_row_frames()]),
#' narrowed to what this message shows, so that it is the frame the message
#' would have read for itself; without a shared frame, that read.
#' @param x A `DTADataSetTabular`.
#' @param raw_table The table as held.
#' @param table_name Its name.
#' @param row_cols The columns the message asks for.
#' @param msg_row_no The row the message is about.
#' @param row_frames The shared frames by table name, possibly empty.
#' @return A data frame, or `NULL` when the table cannot be re-read.
#' @keywords internal
dta_inspect_context_frame <- function(x, raw_table, table_name, row_cols, msg_row_no, row_frames) {
  shared <- row_frames[[table_name]]
  if (is.null(shared)) {
    return(dta_inspect_table_frame(
      raw_table,
      columns = row_cols, max_row = msg_row_no, specs = x@specs,
      validated = x@validation_index[[table_name]]$source_signal
    ))
  }
  shared[, c(dta_inspect_shown_columns(row_cols, names(raw_table)), ".row"), drop = FALSE]
}

#' @title One Read of a Lazy Table for the Row Contexts of Many Messages
#' @description
#' A column-spec or import message is about one row, and `inspect()` shows that
#' row's context. For a lazily held table each message used to open its own
#' scanner and read rows 1 to its row, so a report of N messages over R rows
#' cost O(N * R) -- ten thousand scans of a 60 GB delivery in the case the cap
#' leaves. This reads every row the messages are about, in the columns they
#' show, in one pass over each table, typed by the specs as the scan typed the
#' batches.
#'
#' A table in memory needs none of it, and a spent stream cannot be read. The
#' read takes every column any of the messages shows (see
#' [dta_inspect_shown_columns()]), the table's first columns among them when a
#' message has none of its own there: one `required` finding per row of a
#' column that was not delivered is the usual way to have thousands of messages.
#' @param x A `DTADataSetTabular`.
#' @param msg_rows The `messages()` rows being inspected.
#' @return A named list, by table name, of data frames carrying `.row`; see
#'   `dta_inspect_table_frame()`.
#' @keywords internal
dta_inspect_row_frames <- function(x, msg_rows) {
  row_no <- suppressWarnings(as.numeric(msg_rows$row))
  about_a_row <- msg_rows$source %in% c("columnspec", "import") & !is.na(row_no) & row_no >= 1
  out <- list()
  for (table_name in unique(as.character(msg_rows$target[about_a_row]))) {
    tbl <- x@tables[[table_name]]
    if (!dta_table_is_lazy(tbl) || inherits(tbl, "RecordBatchReader")) {
      next
    }
    dta_assert_table_attached(tbl, table_name)
    mine <- about_a_row & as.character(msg_rows$target) == table_name
    available <- names(tbl)
    wanted <- unique(unlist(lapply(
      unique(as.character(msg_rows$column[mine])),
      function(column) dta_inspect_shown_columns(dta_inspect_row_columns(column), available)
    )))
    out[[table_name]] <- dta_inspect_table_frame(
      tbl,
      columns = wanted, rows = row_no[mine], specs = x@specs,
      validated = x@validation_index[[table_name]]$source_signal
    )
  }
  out
}

#' @export
S7::method(inspect, DTADataSet) <- function(
  x,
  id = NULL,
  source = c("auto", "memory", "artifact"),
  as_tibble = TRUE
) {
  if (inherits(x, "DTAtools::DTADataSetTabular")) {
    return(S7::method(inspect, DTADataSetTabular)(x, id = id, source = source, as_tibble = as_tibble))
  }

  if (inherits(x, "DTAtools::DTADataSetFile")) {
    return(S7::method(inspect, DTADataSetFile)(x, id = id, source = source, as_tibble = as_tibble))
  }

  cli::cli_abort("inspect() is currently implemented for DTADataSetTabular and DTADataSetFile subclasses.")
}

# Inspect record for one metadata import message: an "import" record whose
# import_matches carry the matching import_issues row (same field and reason),
# in the shape the report renders for per-table import errors.
#' @keywords internal
dta_inspect_metadata_message <- function(metadata, msg_row) {
  errors <- metadata_import_errors(metadata)
  hit <- which(errors$column %in% as.character(msg_row$column) &
    errors$reason %in% as.character(msg_row$keyword))
  matches <- errors[utils::head(hit, 1), , drop = FALSE]
  rownames(matches) <- NULL
  list(
    id = as.integer(msg_row$id),
    dataset = NA_character_,
    target = "metadata",
    source = "import",
    severity = as.character(msg_row$severity),
    type = "import",
    headline = sprintf("[metadata] %s", msg_row$message),
    why = paste(
      "A metadata value could not be fully interpreted, so the value",
      "recorded differs from what was written."
    ),
    message = as.character(msg_row$message),
    import_matches = matches
  )
}

#' @export
S7::method(inspect, DTA) <- function(
  x,
  id = NULL,
  source = c("auto", "memory", "artifact"),
  as_tibble = TRUE
) {
  source <- match.arg(source)
  msgs <- messages(x, source = source, as_tibble = FALSE)
  msg_rows <- dta_get_message_rows_by_id(msgs, id)

  # One read of each lazily held table for the row contexts of all its
  # messages, as the dataset method does (see dta_inspect_row_frames()).
  row_frames <- lapply(
    stats::setNames(nm = unique(as.character(msg_rows$dataset[!is.na(msg_rows$dataset)]))),
    function(dataset_name) {
      ds <- x@datasets[[dataset_name]]
      if (inherits(ds, "DTAtools::DTADataSetTabular")) {
        dta_inspect_row_frames(ds, msg_rows[as.character(msg_rows$dataset) %in% dataset_name, , drop = FALSE])
      } else {
        list()
      }
    }
  )

  records <- lapply(seq_len(nrow(msg_rows)), function(i) {
    msg_row <- msg_rows[i, , drop = FALSE]
    if (is.na(msg_row$dataset) && identical(as.character(msg_row$target), "metadata")) {
      return(dta_inspect_metadata_message(x@metadata, msg_row))
    }
    dataset_name <- as.character(msg_row$dataset)
    ds <- x@datasets[[dataset_name]]
    if (is.null(ds) || !inherits(ds, "DTAtools::DTADataSet")) {
      cli::cli_abort("Dataset '{dataset_name}' not found in DTA object.")
    }

    if (inherits(ds, "DTAtools::DTADataSetTabular")) {
      return(dta_inspect_tabular_message(
        ds, msg_row,
        source = source, row_frames = row_frames[[dataset_name]]
      ))
    }

    if (inherits(ds, "DTAtools::DTADataSetFile")) {
      target_name <- as.character(msg_row$target)
      details <- ds@validation_store[[target_name]]

      return(list(
        id = as.integer(msg_row$id),
        dataset = dataset_name,
        target = target_name,
        source = as.character(msg_row$source),
        severity = as.character(msg_row$severity),
        type = "rule",
        headline = sprintf("[%s/%s] %s", dataset_name, target_name, msg_row$message),
        why = "File-level rule checks file presence/readability/non-empty constraints.",
        message = as.character(msg_row$message),
        rule_id = as.character(msg_row$rule_id),
        details = details
      ))
    }

    cli::cli_abort("inspect() is currently implemented for DTADataSetTabular and DTADataSetFile datasets.")
  })

  out <- dta_inspect_records_to_df(records)
  dta_to_tibble_if_available(out, as_tibble = as_tibble)
}
